import { mount } from '@vue/test-utils'
import { afterEach, describe, expect, test, vi } from 'vitest'
import { h, markRaw, nextTick, ref } from 'vue'
import ValuesWindow from '../../src/app/web/components/ValuesWindow.vue'
import { useRepl } from '../../src/app/web/composables/use-repl'
import type { ValuesSnapshot } from '../../src/app/web/composables/use-values'
import { EMBED_CLASS, runEmbeds } from '../../src/app/web/embed/embed'
import { transcriptText } from '../../src/app/web/repl-transcript'
import * as fs from '../../src/fs'
import { LoggingChannel, noRange, type Value } from '../../src/lpm'
import type { ProgramRenderers } from '../../src/lpm/program-renderers'
import type { Category } from '../../src/lpm/renderers'
import HtmlRenderer from '../../src/lpm/renderers/html'
import TextRenderer from '../../src/lpm/renderers/text'
import { RenderOptionsKey } from '../../src/lpm/renderers/vue/render-options'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import '../../src/app/web/renderers'
import Scamper, { initialize } from '../../src/scamper'
import FormattedValue from '../../src/scheme/ast-components/FormattedValue.vue'
import { setTheme } from '../../src/theme'
import { byId, query } from '../dom'
import { runProgram } from './harness.js'

await initialize()

// Renderers that a program sets with `set-renderer!` (#779).

const FRACTION = `
(import renderer)
(import image)
(import html)
(struct fraction (num den))
(define half (fraction 1 2))
(define show-fraction
  (lambda (f)
    (string-append (number->string (fraction-num f)) "/"
                   (number->string (fraction-den f)))))
`

/** Runs `body` after `FRACTION`, one output per line that prints. */
const run = async (body: string) =>
  (await runProgram(FRACTION + body)).filter((line) => line !== 'void')

/** Keeps each value with the renderers it was printed with, as a panel does. */
class Printed extends LoggingChannel {
  readonly values: [Value, ProgramRenderers | undefined][] = []
  override send(v: Value, program?: ProgramRenderers) {
    if (v !== undefined) this.values.push([v, program])
  }
}

/** Runs `src` as the IDE does, which the values can call back into later. */
async function runInIde(src: string): Promise<Printed> {
  const out = new Printed()
  const run = await Scamper.getInstance().execute({ src, out, err: out })
  await run?.done
  expect(out.log).toEqual([])
  return out
}

/** Runs `src` and returns the last value it prints, and the renderers for it. */
async function lastOf(src: string): Promise<[Value, ProgramRenderers | undefined]> {
  const last = (await runInIde(src)).values.at(-1)
  if (last === undefined) throw new Error('nothing was printed')
  return last
}

/** The ways to put a value on a page, each time as another drawing of it. */
const places: [string, (v: Value, category: Category, program?: ProgramRenderers) => HTMLElement][] = [
  ['in a reading', (v, category, program) => {
    const host = document.createElement('div')
    host.append(HtmlRenderer.render(v, { category, program: program?.restart() }))
    return host
  }],
  ['in the IDE', mountIn(ValueRenderer)],
  ['in the IDE, laid out as code is', mountIn(FormattedValue)],
]

/** @returns what puts a value on a page with `component`. */
function mountIn(
  component: typeof ValueRenderer,
): (v: Value, category: Category, program?: ProgramRenderers) => HTMLElement {
  return (value, category, program) => {
    const host = document.createElement('div')
    // From a render function, since mount makes its own props reactive.
    mount(() => h(component, { value, program }), {
      global: { provide: { [RenderOptionsKey as symbol]: ref({ category }) } },
      attachTo: host,
    })
    return host
  }
}

/** Runs `body` after `FRACTION` and shows the last value it prints. */
async function showLast(
  show: (typeof places)[number][1],
  body: string,
  category: Category = 'default',
) {
  const [value, program] = await lastOf(FRACTION + body)
  return show(value, category, program)
}

/** @returns how many drawings `shown` is made of. */
function drawings(shown: HTMLElement): number {
  const host = document.createElement('div')
  host.append(shown)
  return host.querySelectorAll('canvas').length
}

afterEach(() => {
  vi.restoreAllMocks()
  document.body.innerHTML = ''
})

describe('set-renderer!', () => {
  test('applies to what is printed after it, also inside other values', async () => {
    expect(await run(`
      half
      (set-renderer! fraction? show-fraction)
      half
      (list half (fraction 3 4))
      [half {"a" (pair half 1)}]
    `)).toEqual([
      '(fraction 1 2)',
      '1/2',
      '(list 1/2 3/4)',
      '(vector 1/2 {"a" (pair 1/2 1)})',
    ])
  })

  test('changes only how a value is shown', async () => {
    expect(await run(`
      (set-renderer! fraction? show-fraction)
      (fraction-num half)
      (value->string half)
      (equal? half (fraction 1 2))
    `)).toEqual(['1', '"(fraction 1 2)"', '#t'])
  })

  test('the last one set is used', async () => {
    expect(await run(`
      (set-renderer! fraction? show-fraction)
      (set-renderer! (lambda (v) (equal? v half)) (lambda (v) "half"))
      (list half (fraction 3 4))
    `)).toEqual(['(list half 3/4)'])
  })

  test('can be for values that are not structs, and show some as usual', async () => {
    expect(await run(`
      (set-renderer! number? (lambda (n) (if (> n 10) "big" n)))
      (list 1 20 3)
    `)).toEqual(['(list 1 big 3)'])
  })

  test('what a renderer returns is shown by the others', async () => {
    expect(await run(`
      (struct wrapper (inside))
      (set-renderer! fraction? show-fraction "text")
      (set-renderer! wrapper? wrapper-inside "text")
      (wrapper half)
      (wrapper (list half))
    `)).toEqual(['1/2', '(list 1/2)'])
  })

  test('only words will do as text, unless the renderer is for text', async () => {
    const parts = '(lambda (f) (list (fraction-num f) (fraction-den f)))'
    expect(await run(`
      (set-renderer! fraction? ${parts})
      half
      (set-renderer! fraction? ${parts} "text")
      half
      (set-renderer! fraction? show-fraction "debug")
      half
    `)).toEqual(['(fraction 1 2)', '(list 1 2)', '(list 1 2)'])
  })

  test('for a value shown as itself, those inside it still have theirs', async () => {
    // More values deep than renderers may be used, each inside the last.
    const [shown] = await run(`
      (struct link (value next))
      (define chain
        (lambda (n) (if (zero? n) null (link (fraction n 2) (chain (- n 1))))))
      (set-renderer! fraction? show-fraction)
      (set-renderer! link? (lambda (l) l) "text")
      (chain 150)`)
    expect(shown).toContain('(link 150/2 (link 149/2 ')
    expect(shown).toContain('(link 1/2 null)')
    expect(shown).not.toContain('fraction')
  })

  test('refuses a category there is none of', async () => {
    expect(await run('(set-renderer! fraction? show-fraction "pretty")')).toEqual([
      'Runtime error: (set-renderer!) expects a category that is one of ' +
        '"default", "debug", "text", but was given "pretty"',
    ])
  })
})

describe.each(['text', 'default'])('a %s renderer that goes wrong, as text,', (category) => {
  const failing = (render: string) => run(`
    (set-renderer! fraction? ${render} "${category}")
    (list 1 half)
    (list 2 half)
  `)

  test('shows its error where the value would be', async () => {
    const [first, second] = await failing('car')
    expect(first).toMatch(/^\(list 1 Runtime error.*\(car\) expected .*\)$/s)
    expect(second).toMatch(/^\(list 2 Runtime error.*\(car\) expected .*\)$/s)
  })

  test('cannot wait for anything', async () => {
    const [shown] = await failing('(lambda (f) (with-file "a" (lambda (s) s)))')
    expect(shown).toContain('a renderer cannot wait for something else')
  })

  test('can handle its own errors', async () => {
    expect(await failing(
      '(lambda (f) (with-handler (lambda (e) "none") (lambda () (car f))))',
    )).toEqual(['(list 1 none)', '(list 2 none)'])
  })

  test.each([
    ['in many steps', '(let ([f (lambda (x) (f x))]) f)'],
    ['in long ones', '(let ([f (lambda (x) (begin (range 100000) (f x)))]) f)'],
  ])('is stopped if it does not end, %s, and not used again', async (_how, render) => {
    const start = performance.now()
    const [first, second] = await failing(render)
    expect(first).toContain('a renderer took too long to show this value')
    expect(second).toBe('(list 2 (fraction 1 2))')
    expect(performance.now() - start).toBeLessThan(4000)
  })
})

describe('a value shown with itself, or more like it, inside', () => {
  const shown = (render: string, value: string) => run(`
    (set-renderer! (lambda (v) (or (fraction? v) (number? v))) ${render} "text")
    ${value}
  `)

  test('ends, each time it is there', async () => {
    const once = '(list "f" [circular])'
    expect(await shown('(lambda (f) (list "f" f))', '(list half half)')).toEqual([
      `(list ${once} ${once})`,
    ])
    expect(await shown('(lambda (f) (list "f" f))', '(list 1 1)')).toEqual([
      `(list ${once} ${once})`,
    ])
  })

  test('is shown in each place, if its renderer gives one list that holds it', async () => {
    const [list] = await run(`
      (define labelled (list "half is" half))
      (set-renderer! fraction? (lambda (f) labelled) "text")
      (list half half)`)
    const once = '(list "half is" [circular])'
    expect(list).toBe(`(list ${once} ${once})`)
  })

  test.each([
    ['one room', '(string=? (room-name v) "start")'],
    ['every room', '#t'],
  ])('is drawn once if it is linked in a maze, with a renderer for %s', async (_which, isShown) => {
    // Layers of two rooms, each linked to both in the next, the last to the start.
    const [maze] = await run(`
      (struct room (name links))
      (define start (room "start" (vector null null)))
      (define link!
        (lambda (r a b)
          (begin (vector-set! (room-links r) 0 a) (vector-set! (room-links r) 1 b))))
      (define layers
        (lambda (n)
          (if (zero? n)
              (pair start start)
              (let ([next (layers (- n 1))]
                    [a (room "a" (vector (car next) (cdr next)))]
                    [b (room "b" (vector (car next) (cdr next)))])
                (pair a b)))))
      (define first (layers 16))
      (link! start (car first) (cdr first))
      (set-renderer! (lambda (v) (and (room? v) ${isShown}))
        (lambda (v) (list (room-name v) (room-links v))) "text")
      start`)
    expect(maze).toContain('[circular]')
    expect(maze.length).toBeLessThan(5000)
  })

  test('ends for more and more new values', async () => {
    expect((await shown('(lambda (f) (list (fraction 1 1)))', 'half'))[0]).toMatch(
      /^(\(list )+\(fraction 1 1\)\)+$/,
    )
  })

  test.each([
    '(lambda (f) (list (vector "new") (fraction 1 1) (fraction 1 1)))',
    '(lambda (n) (if (number? n) (list (+ n 1) (+ n 2)) n))',
  ])('ends if there are more and more of them: %s', async (render) => {
    const start = performance.now()
    await shown(render, '(list 0 half)')
    expect(performance.now() - start).toBeLessThan(4000)
  })
})

describe('the time that renderers may take', () => {
  /** Shows a list of 99 fractions and then one, each look at the clock taking `ms`. */
  async function shownWhenEachLookTakes(ms: number): Promise<string[]> {
    const { values } = await runInIde(`${FRACTION}
      (set-renderer! fraction? show-fraction)
      (map (lambda (n) (fraction n 1)) (range 1 100))
      half`)
    let now = 0
    vi.spyOn(performance, 'now').mockImplementation(() => (now += ms))
    return values.map(([v, program]) => TextRenderer.render(v, { program }))
  }

  test('is limited for a value and all that is in it, which stops none for good', async () => {
    const [list, after] = await shownWhenEachLookTakes(5)
    expect(list).toMatch(/^\(list 1\/1 .*\(fraction 99 1\)\)$/)
    expect(list).not.toContain('too long')
    expect(after).toBe('1/2')
  })

  test('is limited for each use, after which that renderer is not used', async () => {
    const [list, after] = await shownWhenEachLookTakes(200)
    expect(list).toMatch(/^\(list Runtime error: a renderer took too long/)
    expect(after).toBe('(fraction 1 2)')
  })

  test('is limited in one run, not in the next, for a library used by both', async () => {
    const tree = '(import tree)\n(binary-tree 1 (leaf 2) (leaf 3))'
    let now = 0
    const [slow, slowProgram] = await lastOf(tree)
    vi.spyOn(performance, 'now').mockImplementation(() => (now += 200))
    expect(HtmlRenderer.render(slow, { program: slowProgram }).textContent)
      .toContain('a renderer took too long')
    vi.restoreAllMocks()

    const [next, nextProgram] = await lastOf(tree)
    expect(drawings(HtmlRenderer.render(next, { program: nextProgram }))).toBe(1)
  })
})

describe('where renderers come from', () => {
  /** A file that defines fractions and how to show them. */
  const FILES: Record<string, string> = {
    'fractions.scm': `${FRACTION}
      (define slash "|")
      (set-renderer! fraction?
        (lambda (f) (string-append (number->string (fraction-num f)) slash "2")))
      (export half fraction?)`,
    'other.scm': `(import renderer)
      (set-renderer! (lambda (v) (not (string? v))) (lambda (v) "other"))`,
  }
  const withFiles = () => vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in FILES),
    loadFile: (f: string) => Promise.resolve(FILES[f]),
  } as unknown as ReturnType<typeof fs.getFS>)

  test.each([
    ['(import "fractions.scm")', 'half'],
    ['(import "fractions.scm" fr)', 'fr.half'],
  ])('%s brings the renderers of the file along', async (load, half) => {
    withFiles()
    // `slash` is private to the file, and means something else here.
    expect(await runProgram(`${load}\n(define slash 0)\n(list ${half})`)).toEqual([
      '(list 1|2)',
    ])
  })

  test('the newest is used, whether it was set or imported', async () => {
    withFiles()
    const mine = '(import renderer)\n(set-renderer! (lambda (v) (fraction? v)) (lambda (f) "mine"))'
    const last = async (src: string) => (await runProgram(src)).at(-1)
    expect(await last(`(import "fractions.scm")\n${mine}\nhalf`)).toBe('mine')
    expect(await last(`
      (import "fractions.scm")
      (import "other.scm" o)
      half`)).toBe('other')
    expect(await last(`
      (import "other.scm" o)
      (import "fractions.scm")
      half`)).toBe('1|2')
  })

  test('a file imported twice has its renderers used once', async () => {
    withFiles()
    FILES['double.scm'] = `(import renderer)
      (set-renderer! number? (lambda (n) (* n 2)) "text")`
    for (const [a, b] of [['', ''], [' d', ' d'], ['', ' d']]) {
      expect(await runProgram(`(import "double.scm"${a})\n(import "double.scm"${b})\n5`))
        .toEqual(['10'])
    }
  })

  test('two files imported under one name both bring theirs', async () => {
    withFiles()
    FILES['plain.scm'] = '(define-export x 1)'
    expect(await runProgram('(import "fractions.scm" m)\n(import "plain.scm" m)\nm.half'))
      .toEqual(['1|2'])
  })

  test("a file whose name is used again leaves the program's own library alone", async () => {
    withFiles()
    FILES['trees.scm'] = '(import tree)'
    FILES['plain.scm'] = '(define-export x 1)'
    const [value, program] = await lastOf(`
      (import tree)
      (import "trees.scm" f)
      (import "plain.scm" f)
      (leaf 1)`)
    expect(drawings(HtmlRenderer.render(value, { program }))).toBe(1)
  })

  test('another program has none of them', async () => {
    await run('(set-renderer! number? (lambda (n) "n"))')
    expect(await runProgram('1')).toEqual(['1'])
  })

  test('the REPL has those of the file, and of the entries before', async () => {
    const repl = useRepl()
    await repl.open('f.scm', `${FRACTION}(set-renderer! fraction? show-fraction)`)
    try {
      await repl.submit('half')
      await repl.submit('(set-renderer! fraction? (lambda (f) "new"))')
      await repl.submit('(list half)')
      expect(transcriptText(repl.entries.value)).toBe(
        'half\n1/2\n(set-renderer! fraction? (lambda (f) "new"))\n(list half)\n(list new)',
      )
    } finally {
      repl.close()
    }
  })

  test('a reading that continues another has those of the first', async () => {
    document.body.innerHTML = `
      <div class="${EMBED_CLASS}" id="a"></div>
      <div class="${EMBED_CLASS}" id="b" data-continues>(list half)</div>
      <div class="${EMBED_CLASS}" id="c">(list 1)</div>`
    byId('a').textContent = `${FRACTION}(set-renderer! list? (lambda (l) "a list"))`
    await runEmbeds()
    expect(byId('b').textContent).toContain('a list')
    expect(byId('c').textContent).not.toContain('a list')
  })
})

describe.each(places)('%s', (_where, show) => {
  test('words are shown without quotes, and code around them as usual', async () => {
    const shown = await showLast(show, `
      (set-renderer! fraction? show-fraction)
      (list half "a")`)
    expect(shown.textContent.replace(/\s+/g, ' ')).toBe('(list 1/2 "a")')
  })

  test('an image is drawn, also inside a list, but not as text', async () => {
    const body = `
      (set-renderer! fraction? (lambda (f) (solid-circle 10 "red")))
      (list half)`
    expect((await showLast(show, body)).querySelectorAll('canvas')).toHaveLength(1)
    const text = await showLast(show, body, 'text')
    expect(text.querySelector('canvas')).toBeNull()
    expect(text.textContent).toBe('(list (fraction 1 2))')
  })

  test('a picture made from a picture is not made from that one again', async () => {
    const shown = await showLast(show, `
      (set-renderer! image? (lambda (i) (beside i (solid-square 3 "blue"))))
      (list (solid-square 10 "red") (solid-square 20 "red"))`)
    expect([...shown.querySelectorAll('canvas')].map((c) => c.width)).toEqual([13, 23])
  })

  test('each category has its own', async () => {
    const body = `
      (set-renderer! fraction? (lambda (f) "usual"))
      (set-renderer! fraction? (lambda (f) "parts") "debug")
      (set-renderer! fraction? (lambda (f) "words") "text")
      half`
    expect((await showLast(show, body)).textContent).toBe('usual')
    expect((await showLast(show, body, 'debug')).textContent).toBe('parts')
    expect((await showLast(show, body, 'text')).textContent).toBe('words')
  })

  test('boxes are drawn for a value that has only a usual renderer', async () => {
    const shown = await showLast(show, `
      (set-renderer! fraction? show-fraction)
      half`, 'debug')
    expect(shown.textContent).toContain('num')
    expect(shown.textContent).not.toContain('1/2')
  })

  test('a renderer for boxes is used inside them', async () => {
    const shown = await showLast(show, `
      (set-renderer! fraction? show-fraction "debug")
      (list half)`, 'debug')
    expect(shown.textContent).toContain('1/2')
    expect(shown.textContent).not.toContain('num')
  })

  test('an error is shown in place of the value', async () => {
    const shown = await showLast(show, `
      (set-renderer! fraction? car)
      (list half)`)
    expect(shown.textContent).toMatch(/car\)?:? expected pair or nonempty-list/)
    expect(shown.textContent).toMatch(/^\(list .*\)$/s)
  })

  test('nothing is asked about void, which shows as nothing', async () => {
    const [, program] = await lastOf(`${FRACTION}
      (set-renderer! (lambda (v) (> (string-length v) 3)) (lambda (v) "long"))
      "a string"`)
    expect(show(undefined, 'default', program).textContent).toBe('')
    expect(show('a string', 'default', program).textContent).toBe('long')
  })

  test('an element is shown in each place that its value has', async () => {
    const body = `
      (set-renderer! (lambda (v) (or (fraction? v) (number? v)))
        (lambda (v) (button "Go" (lambda () 0))))
      (list half 1 half 1)`
    const [value, program] = await lastOf(FRACTION + body)
    // Again, as when it is scrolled back into view.
    for (let i = 0; i < 2; i++) {
      expect(show(value, 'default', program).querySelectorAll('button')).toHaveLength(4)
    }
  })

  test('each file that is chosen gives a value shown anew', async () => {
    const [value, program] = await lastOf(`${FRACTION}
      (define seen (vector 0))
      (set-renderer! vector? (lambda (v) (string-append "seen " (number->string (vector-ref v 0)))))
      (with-file-chooser
        (lambda (s) (begin (vector-set! seen 0 (+ 1 (vector-ref seen 0))) seen)))`)
    const shown = show(value, 'default', program)
    for (const n of ['1', '2', '3']) {
      const input = query(shown, 'input')
      Object.defineProperty(input, 'files', {
        value: [new File(['text'], 'a.txt')], configurable: true,
      })
      input.dispatchEvent(new Event('change'))
      await vi.waitFor(() => { expect(shown.textContent).toContain(`seen ${n}`) })
    }
  })

  test('drawing a value again gives the same, and does not run the renderer', async () => {
    const [value, program] = await lastOf(`${FRACTION}
      (set-renderer! fraction? (lambda (f) (list (random 1000000000) (fraction 1 1))))
      half`)
    const first = show(value, 'default', program).textContent
    for (let i = 0; i < 5; i++) {
      expect(show(value, 'default', program).textContent).toBe(first)
    }
  })

  test('a value may show itself, or more like it, without end', async () => {
    expect((await showLast(show, `
      (set-renderer! fraction? (lambda (f) (list f)))
      half`)).textContent).toBe('(list [circular])')
    expect((await showLast(show, `
      (set-renderer! fraction? (lambda (f) (list (fraction 1 1))))
      half`)).textContent).toMatch(/^(\(list )+\(fraction 1 1\)\)+$/)
  })
})

test.each(places)('%s, a button that a renderer makes runs its procedure', async (_where, show) => {
  const out = await runInIde(`${FRACTION}
    (set-renderer! fraction?
      (lambda (f) (button "Go" (lambda () (error (show-fraction f))))))
    half`)
  const [value, program] = out.values[0]
  query(show(value, 'default', program), 'button').click()
  await vi.waitFor(() => {
    expect(out.log).toEqual([expect.stringContaining('1/2')])
  })
})

test('a renderer has the recursion depth that the program set', async () => {
  const deep = (limit: string) => run(`
    ${limit}
    (define count (lambda (n) (if (zero? n) 0 (+ 1 (count (- n 1))))))
    (set-renderer! fraction? (lambda (f) (number->string (count 20000))))
    half`)
  expect((await deep(''))[0]).toContain('count kept calling itself')
  expect(await deep('(set-maximum-recursion-depth! 100000)')).toEqual(['20000'])
})

test('a new theme runs the renderers again', async () => {
  setTheme('light')
  try {
    const shown = await showLast(places[1][1], `
      (set-renderer! fraction? (lambda (f) (if (dark-mode?) "dark" "light")))
      half`)
    expect(shown.textContent).toBe('light')
    document.documentElement.style.colorScheme = 'dark'
    setTheme('dark')
    await nextTick()
    expect(shown.textContent).toBe('dark')
  } finally {
    document.documentElement.style.colorScheme = ''
    setTheme('light')
  }
})

test('each cell of the Values panel is a place of its own', async () => {
  const [, program] = await lastOf(`${FRACTION}
    (set-renderer! number? (lambda (n) (button "Go" (lambda () 0))))
    1`)
  const row = (n: number) => ({ args: [n], parent: undefined, finished: true, value: n })
  const panel = mount(ValuesWindow, {
    props: {
      isStale: false,
      snapshot: markRaw<ValuesSnapshot>({
        kind: 'values', expression: '(f n)', range: noRange, examples: [], example: 0,
        params: ['n'], rows: [row(1), row(2), row(1)], started: true,
        end: { tag: 'finished' }, program,
      }),
    },
  })
  expect(panel.findAll('td button')).toHaveLength(6)
})

test('copying the REPL gives what it shows', async () => {
  const repl = useRepl()
  await repl.open('f.scm', `${FRACTION}
    (set-renderer! fraction? (lambda (f) (number->string (random 1000000000))))`)
  try {
    await repl.submit('half')
    const [{ values, programs }] = repl.entries.value
    const shown = places[1][1](values[0], 'default', programs[0]).textContent
    expect(transcriptText(repl.entries.value)).toBe(`half\n${shown}`)
  } finally {
    repl.close()
  }
})
