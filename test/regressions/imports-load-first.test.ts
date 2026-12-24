import { afterEach, beforeAll, describe, expect, test, vi } from 'vitest'
import * as fs from '../../src/fs'
import { useRepl } from '../../src/app/web/composables/use-repl'
import { transcriptText } from '../../src/app/web/repl-transcript'
import { EMBED_CLASS, runEmbeds } from '../../src/app/web/embed/embed'
import { computeDiagnostics } from '../../src/app/web/codemirror/lsp/diagnostics'
import { computeLineStarts } from '../../src/app/web/codemirror/lsp/positions'
import { LoggingChannel, mkLoc } from '../../src/lpm'
import TextRenderer from '../../src/lpm/renderers/text'
import Scamper, { initialize } from '../../src/scamper'
import { byId } from '../dom'
import { runProgram } from '../harness.js'

// #868: an import was a statement that suspended the program while its file
// loaded, so what one meant depended on how far the program had got, and each
// import of a file ran it again. Now every file that a program imports loads
// before its first statement runs, once.

beforeAll(async () => {
  await initialize()
})

afterEach(() => {
  vi.restoreAllMocks()
})

/** Backs file imports with `files`. @returns the name of each file read, in order */
function mockFS(files: Record<string, string>): string[] {
  const read: string[] = []
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in files),
    loadFile: (f: string) => {
      read.push(f)
      return Promise.resolve(files[f])
    },
  } as unknown as ReturnType<typeof fs.getFS>)
  return read
}

const COUNTER = {
  'counter.scm': '(define-export count (ref 0))',
  'inc.scm': `(import "counter.scm")
    (define-export inc (lambda () (ref-set! count (+ (deref count) 1))))`,
}

const LATE = 'Imports must come before everything else in a file'

describe('imports come first', () => {
  test('a later one is an error, and nothing runs', async () => {
    const read = mockFS(COUNTER)
    expect(await runProgram('(display 1)\n(import image)\n(import "counter.scm")')).toEqual([
      `Parser error [2:1-2:14]: ${LATE}`,
      `Parser error [3:1-3:22]: ${LATE}`,
    ])
    expect(read).toEqual([])
  })

  test('also in an imported file', async () => {
    mockFS({ 'm.scm': '(define x 1)\n(import image)' })
    expect(await runProgram('(import "m.scm")\n(display 1)')).toEqual([
      `Parser error [m.scm 2:1-2:14]: ${LATE}`,
    ])
  })

  test('comments may come before them', async () => {
    mockFS(COUNTER)
    expect(await runProgram('; hello\n(import "counter.scm")\n; a\n(import image)\n(deref count)'))
      .toEqual(['0'])
  })

  test('the editor says so too, but not of one after a form that is not finished', async () => {
    const messages = async (src: string) =>
      (await computeDiagnostics(src, computeLineStarts(src))).map((d) => d.message)
    expect(await messages('(define x 1)\n(import image)')).toEqual([LATE])
    expect(await messages('(import \n(import image)')).not.toContain(LATE)
    // It is only in the wrong place, so what it brings is still known.
    expect(await messages('(define x 1)\n(import image)\n(circle nope)'))
      .toEqual([LATE, "Undefined variable 'nope'"])
  })
})

describe('each file loads once', () => {
  test('so files that share one share its state', async () => {
    const read = mockFS(COUNTER)
    expect(await runProgram(`(import "counter.scm")
      (import "inc.scm")
      (inc)
      (inc)
      (deref count)`)).toEqual(['void', 'void', '2'])
    expect(read).toEqual(['counter.scm', 'inc.scm'])
  })

  test('even if the program does not import that file itself', async () => {
    const read = mockFS({
      ...COUNTER,
      'show.scm': `(import "counter.scm")
        (define-export show (lambda () (deref count)))`,
    })
    expect(await runProgram('(import "inc.scm")\n(import "show.scm")\n(inc)\n(inc)\n(show)'))
      .toEqual(['void', 'void', '2'])
    expect(read).toEqual(['inc.scm', 'counter.scm', 'show.scm'])
  })

  test('also under two names', async () => {
    const read = mockFS(COUNTER)
    expect(await runProgram(`(import "counter.scm" a)
      (import "counter.scm" b)
      (ref-set! a.count 5)
      (deref b.count)`)).toEqual(['void', '5'])
    expect(read).toEqual(['counter.scm'])
  })

  test('files that import each other are an error', async () => {
    mockFS({
      'a.scm': '(import "b.scm")\n(define-export a 1)',
      'b.scm': '(import "a.scm")\n(define-export b 1)',
    })
    expect(await runProgram('(import "a.scm")\n(display 1)')).toEqual([
      expect.stringMatching(/^Runtime error \[b.scm 1:1-1:16\]: Cannot import file "a.scm" here/),
    ])
  })

  test('so does one that imports itself', async () => {
    mockFS({ 'a.scm': '(import "a.scm")' })
    expect(await runProgram('(import "a.scm")\n(display 1)')).toEqual([
      expect.stringMatching(/^Runtime error \[a.scm 1:1-1:16\]: Cannot import file "a.scm" here/),
    ])
  })
})

describe('a program does not run if one of its imports fails', () => {
  test.each([
    ['is missing', {}, 'Attempted to import file "m.scm" but it does not exist!'],
    ['does not parse', { 'm.scm': '(define x' }, 'Parser error [m.scm 1:1-1:1]'],
    ['has an error as it runs', { 'm.scm': '(define-export x 1)\n(car 5)' },
      'Runtime error [m.scm 2:1-2:7]: (car) expected pair'],
    ['imports one that fails', { 'm.scm': '(import "n.scm")' },
      'Attempted to import file "n.scm" but it does not exist!'],
  ])('because it %s', async (_why, files, message) => {
    mockFS(files)
    expect(await runProgram('(import "m.scm")\n(display 1)')).toEqual([
      expect.stringContaining(message),
    ])
  })

  test('because it names no library', async () => {
    mockFS({ 'm.scm': '(import nope)' })
    expect(await runProgram('(import nope)\n(import "m.scm")\n(display 1)')).toEqual([
      'Runtime error [1:1-1:13]: No such built-in library: nope',
      'Runtime error [m.scm 1:1-1:13]: No such built-in library: nope',
    ])
  })

  test('and stepping one of its statements shows why', async () => {
    mockFS({ 'm.scm': '(car 5)' })
    const trace = await Scamper.getInstance().traceStatement({
      src: '(import "m.scm")\n(+ 1 (* 2 3))',
      cursorLoc: mkLoc(2, 1, 17),
      err: new LoggingChannel(true),
    })
    expect(trace?.steps.map((s) => TextRenderer.render(s))).toEqual([
      expect.stringContaining('[m.scm 1:1-1:7]: (car) expected pair'),
    ])
  })

  test('every failure is reported, and each of them once', async () => {
    const read = mockFS({
      'bad.scm': '(car 5)',
      'user.scm': '(import "bad.scm")\n(display "no")',
      'good.scm': '(define-export x 1)',
    })
    expect(await runProgram(`(import "bad.scm")
      (import "user.scm")
      (import "missing.scm")
      (import "good.scm")
      (display x)`)).toEqual([
      expect.stringContaining('[bad.scm 1:1-1:7]'),
      expect.stringContaining('"missing.scm" but it does not exist'),
    ])
    expect(read).toEqual(['bad.scm', 'user.scm', 'good.scm'])
  })
})

/** Opens a REPL on `src` and enters each of `entries`. @returns its transcript */
async function inRepl(src: string, entries: string[]) {
  const repl = useRepl()
  await repl.open('main.scm', src)
  try {
    for (const entry of entries) await repl.submit(entry)
    return {
      banner: repl.banner.value,
      context: repl.context.value,
      text: transcriptText(repl.entries.value),
    }
  } finally {
    repl.close()
  }
}

describe('a program that continues another', () => {
  test('a REPL entry shares the files of the program before it', async () => {
    const read = mockFS(COUNTER)
    const { text } = await inRepl('(import "counter.scm")', [
      '(import "inc.scm")', '(inc)', '(import "counter.scm")', '(deref count)',
    ])
    expect(text).toMatch(/\(deref count\)\n1$/)
    expect(read).toEqual(['counter.scm', 'inc.scm'])
  })

  test('the newest meaning of a name wins', async () => {
    mockFS({ 'm.scm': '(define-export x "imported")' })
    const { text } = await inRepl('(define x "mine")\n(define f (lambda () x))', [
      '(import "m.scm")', 'x', '(f)', '(define x "newer")', '(f)',
    ])
    expect(text).toBe(`(import "m.scm")
x
"imported"
(f)
"imported"
(define x "newer")
(f)
"newer"`)
  })

  test('importing a file again makes its names the newest', async () => {
    mockFS({ 'a.scm': '(define-export x "a")', 'b.scm': '(define-export x "b")' })
    const { text } = await inRepl('(import "a.scm")', ['(import "b.scm")', '(import "a.scm")', 'x'])
    expect(text).toMatch(/\nx\n"a"$/)
  })

  test('a qualified import leaves a definition alone', async () => {
    mockFS({ 'm.scm': '(define-export x "imported")' })
    const { text } = await inRepl('(define x "mine")', ['(import "m.scm" m)', '(list x m.x)'])
    expect(text).toMatch(/\(list "mine" "imported"\)$/)
  })

  test('an entry whose import fails leaves the session as it was', async () => {
    mockFS({})
    const { context, text } = await inRepl('(define x 1)', ['(import "missing.scm")', 'x'])
    expect(text).toMatch(/does not exist!\nx\n1$/)
    expect(context).toBe('(define x 1)\nx')
  })

  test('the REPL says when the file did not run because of an import', async () => {
    mockFS({})
    const { banner, context } = await inRepl('(import "missing.scm")\n(define x 1)', [])
    expect(banner).toBe('main.scm did not run, so only the standard library is available here.')
    expect(context).toBe('')
  })

  test('a reading shares the files of the one that it continues', async () => {
    const read = mockFS(COUNTER)
    document.body.innerHTML = `
      <div class="${EMBED_CLASS}">(import "counter.scm") (import "inc.scm") (inc)</div>
      <div class="${EMBED_CLASS}" id="b" data-continues>(import "counter.scm") (deref count)</div>`
    await runEmbeds()
    expect(byId('b').textContent).toMatch(/1$/)
    expect(read).toEqual(['counter.scm', 'inc.scm'])
  })
})

test('stopping an import entry of a REPL leaves the session usable', async () => {
  let started: () => void = () => undefined
  let finish: (src: string) => void = () => undefined
  const reading = new Promise<void>((resolve) => { started = resolve })
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: () => Promise.resolve(true),
    loadFile: () => {
      started()
      return new Promise<string>((resolve) => { finish = resolve })
    },
  } as unknown as ReturnType<typeof fs.getFS>)
  const out = new LoggingChannel(true)
  const session = Scamper.getInstance().startRepl({ out, err: out })
  await session.evaluate('(define x 7)')
  const entry = session.evaluate('(import "slow.scm")')
  await reading
  session.interrupt()
  await entry
  finish('(display "too late")')
  await session.evaluate('x')
  session.end()
  expect(out.log).toEqual([expect.stringContaining('cancelled'), '7'])
})
