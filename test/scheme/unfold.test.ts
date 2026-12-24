import { beforeAll, beforeEach, describe, expect, test } from 'vitest'
import Scamper, { initialize } from '../../src/scamper'
import { localBackend, setBackend } from '../../src/fs'
import { DiscardOutput } from '../../src/lpm/output/discard'
import { SimpleErrorChannel } from '../../src/lpm/output/simple-error'
import { mkLoc } from '../../src/lpm/range'
import { expToString } from '../../src/scheme/ast'
import { traceStepExp } from '../../src/scheme/trace'
import { MAX_UNFOLDED_LENGTH } from '../../src/scheme/unfold'
import { builtinLibs } from '../../src/lib'
import { MockFileSystem } from '../stubs/mock-file-system'
import { reductionTrace, runProgram, runProgramTraced } from '../harness.js'

// A call to one of these library functions unfolds in a trace into an
// expression equal to it (#434, src/scheme/unfold.ts), rather than becoming its
// value in one step as every other library call does.

let fs: MockFileSystem

beforeAll(async () => {
  await initialize()
})
beforeEach(async () => {
  fs = await MockFileSystem.create()
  setBackend(localBackend(fs))
})

describe('map unfolds into a list of calls (#434)', () => {
  test("the issue's own program", async () => {
    const f = '(lambda (x) (* 3 x))'
    expect(await reductionTrace(`(map ${f} (list 1 2 3))`)).toEqual([
      `(map ${f} (list 1 2 3))`,
      `(list (${f} 1) (${f} 2) (${f} 3))`,
      `(list (* 3 1) (${f} 2) (${f} 3))`,
      `(list 3 (${f} 2) (${f} 3))`,
      `(list 3 (* 3 2) (${f} 3))`,
      `(list 3 6 (${f} 3))`,
      '(list 3 6 (* 3 3))',
      '(list 3 6 9)',
    ])
  })

  test('several lists, element by element', async () => {
    expect(
      await reductionTrace(
        '(define add (lambda (a b) (+ a b)))\n(map add (list 1 2) (list 10 20))',
      ),
    ).toEqual([
      '(lambda (a b) (+ a b))',
      '(map add (list 1 2) (list 10 20))',
      '(list (add 1 10) (add 2 20))',
      '(list (+ 1 10) (add 2 20))',
      '(list 11 (add 2 20))',
      '(list 11 (+ 2 20))',
      '(list 11 22)',
    ])
  })

  test('an empty list', async () => {
    expect(await reductionTrace('(map sqrt null)')).toEqual([
      '(map sqrt null)',
      'null',
    ])
  })

  test('its arguments are worked out first', async () => {
    expect(await reductionTrace('(map sqrt (list (+ 1 3)))')).toEqual([
      '(map sqrt (list (+ 1 3)))',
      '(map sqrt (list 4))',
      '(list (sqrt 4))',
      '(list 2)',
    ])
  })

  test('inside a function of the student and a larger expression', async () => {
    expect(
      await reductionTrace(
        '(define roots (lambda (l) (map sqrt l)))\n(length (roots (list 4)))',
      ),
    ).toEqual([
      '(lambda (l) (map sqrt l))',
      '(length (roots (list 4)))',
      '(length (map sqrt (list 4)))',
      '(length (list (sqrt 4)))',
      '(length (list 2))',
      '1',
    ])
  })
})

describe('the other functions that walk a list', () => {
  test('filter takes one element at a time', async () => {
    expect(await reductionTrace('(filter odd? (list 1 2))')).toEqual([
      '(filter odd? (list 1 2))',
      '(if (odd? 1) (cons 1 (filter odd? (list 2))) (filter odd? (list 2)))',
      '(if #t (cons 1 (filter odd? (list 2))) (filter odd? (list 2)))',
      '(cons 1 (filter odd? (list 2)))',
      '(cons 1 (if (odd? 2) (cons 2 (filter odd? null)) (filter odd? null)))',
      '(cons 1 (if #f (cons 2 (filter odd? null)) (filter odd? null)))',
      '(cons 1 (filter odd? null))',
      '(cons 1 null)',
      '(list 1)',
    ])
  })

  test('fold shows the accumulator first, fold-left second', async () => {
    expect(await reductionTrace('(fold - 0 (list 1 2))')).toEqual([
      '(fold - 0 (list 1 2))',
      '(fold - (- 0 1) (list 2))',
      '(fold - -1 (list 2))',
      '(fold - (- -1 2) null)',
      '(fold - -3 null)',
      '-3',
    ])
    expect(await reductionTrace('(fold-left - 0 (list 1 2))')).toEqual([
      '(fold-left - 0 (list 1 2))',
      '(fold-left - (- 1 0) (list 2))',
      '(fold-left - 1 (list 2))',
      '(fold-left - (- 2 1) null)',
      '(fold-left - 1 null)',
      '1',
    ])
  })

  test('fold-right and reduce-right nest their calls', async () => {
    expect(await reductionTrace('(fold-right - 0 (list 1 2))')).toEqual([
      '(fold-right - 0 (list 1 2))',
      '(- 1 (fold-right - 0 (list 2)))',
      '(- 1 (- 2 (fold-right - 0 null)))',
      '(- 1 (- 2 0))',
      '(- 1 2)',
      '-1',
    ])
    expect(await reductionTrace('(reduce-right - (list 1 2 3))')).toEqual([
      '(reduce-right - (list 1 2 3))',
      '(- 1 (reduce-right - (list 2 3)))',
      '(- 1 (- 2 (reduce-right - (list 3))))',
      '(- 1 (- 2 3))',
      '(- 1 -1)',
      '2',
    ])
  })

  test.each(['reduce', 'reduce-left'])(
    '%s combines the first two elements',
    async (name) => {
      expect(await reductionTrace(`(${name} + (list 1 2 3 4))`)).toEqual([
        `(${name} + (list 1 2 3 4))`,
        `(${name} + (list (+ 1 2) 3 4))`,
        `(${name} + (list 3 3 4))`,
        `(${name} + (list (+ 3 3) 4))`,
        `(${name} + (list 6 4))`,
        '(+ 6 4)',
        '10',
      ])
      expect(await reductionTrace(`(${name} + (list 1))`)).toEqual([
        `(${name} + (list 1))`,
        '1',
      ])
    },
  )

  test('andmap and ormap become and and or', async () => {
    expect(await reductionTrace('(andmap odd? (list 1 2 3))')).toEqual([
      '(andmap odd? (list 1 2 3))',
      '(and (odd? 1) (odd? 2) (odd? 3))',
      '(and #t (odd? 2) (odd? 3))',
      '(and (odd? 2) (odd? 3))',
      '(and #f (odd? 3))',
      '#f',
    ])
    expect(await reductionTrace('(ormap < (list 2 1) (list 1 2))')).toEqual([
      '(ormap < (list 2 1) (list 1 2))',
      '(or (< 2 1) (< 1 2))',
      '(or #f (< 1 2))',
      '(or (< 1 2))',
      '(or #t)',
      '#t',
    ])
    expect(await reductionTrace('(andmap odd? null)')).toEqual([
      '(andmap odd? null)',
      '#t',
    ])
    expect(await reductionTrace('(ormap odd? null)')).toEqual([
      '(ormap odd? null)',
      '#f',
    ])
  })

  test('vector-map and vector-filter', async () => {
    expect(await reductionTrace('(vector-map sqrt (vector 4 9))')).toEqual([
      '(vector-map sqrt (vector 4 9))',
      '(vector (sqrt 4) (sqrt 9))',
      '(vector 2 (sqrt 9))',
      '(vector 2 3)',
    ])
    expect(await reductionTrace('(vector-filter odd? (vector 1))')).toEqual([
      '(vector-filter odd? (vector 1))',
      '(list->vector (filter odd? (list 1)))',
      '(list->vector (if (odd? 1) (cons 1 (filter odd? null)) (filter odd? null)))',
      '(list->vector (if #t (cons 1 (filter odd? null)) (filter odd? null)))',
      '(list->vector (cons 1 (filter odd? null)))',
      '(list->vector (cons 1 null))',
      '(list->vector (list 1))',
      '(vector 1)',
    ])
  })
})

describe('a list of functions shows each one', () => {
  // As a value it prints them as `[Function: ##anonymous##]`, and a trace leaves
  // out any step with a `##` name in it.
  test('while it is walked', async () => {
    const twice = '(lambda (x) (* x 2))'
    const src = `(fold (lambda (acc f) (f acc)) 4 (list sqrt ${twice}))`
    const trace = await reductionTrace(src)
    expect(trace.slice(0, 2)).toEqual([
      src,
      `(fold (lambda (acc f) (f acc)) ((lambda (acc f) (f acc)) 4 sqrt) (list ${twice}))`,
    ])
  })

  test('from a variable, if each has a name', async () => {
    expect(
      await reductionTrace('((lambda (fs) (length fs)) (list sqrt abs))'),
    ).toEqual([
      '((lambda (fs) (length fs)) (list sqrt abs))',
      '(length (list sqrt abs))',
      '2',
    ])
  })

  test('as the result, though a variable with a lambda in it shows its name', async () => {
    const f = '(lambda (x) x)'
    expect(await reductionTrace(`(define fs (list sqrt ${f}))\n(cdr fs)`)).toEqual([
      `(list sqrt ${f})`,
      '(cdr fs)',
      `(list ${f})`,
    ])
  })
})

describe('a function that names the list it is in', () => {
  // Drawing the list drew the function, whose body drew the list again.
  test('at top level', async () => {
    const f = '(lambda (n) (if (= n 0) 0 ((car ops) (- n 1))))'
    expect(
      await reductionTrace(`(define ops (list ${f}))\n((car ops) 1)`),
    ).toEqual([
      `(list ${f})`,
      '((car ops) 1)',
      `(${f} 1)`,
      '(if (= 1 0) 0 ((car ops) (- 1 1)))',
      '(if #f 0 ((car ops) (- 1 1)))',
      '((car ops) (- 1 1))',
      `(${f} (- 1 1))`,
      `(${f} 0)`,
      '(if (= 0 0) 0 ((car ops) (- 0 1)))',
      '(if #t 0 ((car ops) (- 0 1)))',
      '0',
    ])
  })

  test('in a let, and while the list is walked', async () => {
    const src = '(let ([fs (list (lambda (x) (length fs)))]) (map (lambda (f) (f 0)) fs))'
    const trace = await reductionTrace(src)
    expect(trace[0]).toBe(src)
    expect(trace.at(-1)).toBe('(list 1)')
  })

  test('in a list inside the list', async () => {
    const fs = '(list car (list (lambda (x) (length fs))))'
    expect(
      await reductionTrace(`(define fs ${fs})\n(+ 1 (length fs))`),
    ).toEqual([fs, '(+ 1 (length fs))', '(+ 1 2)', '3'])
  })

  test('through another variable, each in a list inside a list', async () => {
    const trace = await reductionTrace(`
      (define fs (list car (list (lambda (x) (length gs)))))
      (define gs (list cdr (list (lambda (x) (length fs)))))
      (+ (length fs) (length gs))`)
    expect(trace.slice(-4)).toEqual([
      '(+ (length fs) (length gs))',
      '(+ 2 (length gs))',
      '(+ 2 2)',
      '4',
    ])
  })
})

describe('|> works out each stage within one step', () => {
  test('a stage shows only its value', async () => {
    expect(
      await reductionTrace('(|> 10 number->string string-length)'),
    ).toEqual([
      '(|> 10 number->string string-length)',
      '(|> "10" string-length)',
      '2',
    ])
  })

  test('and so does one that takes many steps, or calls map', async () => {
    const roots = '(lambda (l) (map sqrt l))'
    const sum = '(lambda (l) (reduce + l))'
    expect(await reductionTrace(`(|> (list 4 9) ${roots} ${sum})`)).toEqual([
      `(|> (list 4 9) ${roots} ${sum})`,
      `(|> (list 2 3) ${sum})`,
      '5',
    ])
  })

  test('a stage can wait for a file', async () => {
    await fs.saveFile('data.txt', 'hello')
    const read = '(lambda (f) (with-file f string-length))'
    expect(await reductionTrace(`(+ 1 (|> "data.txt" ${read} sqr))`)).toEqual([
      `(+ 1 (|> "data.txt" ${read} sqr))`,
      '(+ 1 (|> 5 sqr))',
      '(+ 1 25)',
      '26',
    ])
  })

  test('a stage that fails does not hide the next statement', async () => {
    const trace = await reductionTrace(
      '(|> 1 number->string sqrt)\n(map sqrt (list 4))',
    )
    expect(trace[1]).toBe('(|> "1" sqrt)')
    expect(trace[2]).toContain('expected a number')
    expect(trace.slice(3)).toEqual([
      '(map sqrt (list 4))',
      '(list (sqrt 4))',
      '(list 2)',
    ])
  })

  test('a value with no stages', async () => {
    expect(await reductionTrace('(|> 1)')).toEqual(['(|> 1)', '1'])
  })
})

describe('a composed function becomes nested calls', () => {
  test.each(['compose', 'o'])('from %s', async (name) => {
    const trace = await reductionTrace(`((${name} sqrt abs) -4)`)
    expect(trace[0]).toBe(`((${name} sqrt abs) -4)`)
    // `o` is `compose` by another name, and shows as it.
    expect(trace.slice(name === 'o' ? 2 : 1)).toEqual([
      '(sqrt (abs -4))',
      '(sqrt 4)',
      '2',
    ])
  })

  // The prelude does not mark what `compose` returns, so it is known by its
  // code (`composedFns` in raise.ts). This fails if `compose` is rewritten in
  // a way that needs that function to change too.
  test('it is known by the code of compose, and shows as the call', async () => {
    expect(await reductionTrace('(map (compose sqrt abs) (list -4))')).toEqual([
      '(map (compose sqrt abs) (list -4))',
      '(list ((compose sqrt abs) -4))',
      '(list (sqrt (abs -4)))',
      '(list (sqrt 4))',
      '(list 2)',
    ])
    expect(await reductionTrace('(compose)')).toEqual(['(compose)'])
  })

  test('one with a name keeps it', async () => {
    expect(
      await reductionTrace('(define f (compose sqrt abs))\n(f -4)'),
    ).toEqual(['(compose sqrt abs)', '(f -4)', '(sqrt (abs -4))', '(sqrt 4)', '2'])
  })
})

/** Calls to `f`, which must be `(lambda (x) ...)` or take two arguments. */
const UNARY = [
  '(map f (list 1 2 3))',
  '(filter f (list 1 2 3))',
  '(andmap f (list 1 3 2 5))',
  '(ormap f (list 2 4 1 6))',
  '(vector-map f (vector 1 2 3))',
  '(vector-filter f (vector 1 2 3))',
  '(|> 1 f not not not)',
  '((compose not f) 3)',
]
const BINARY = [
  '(map f (list 1 2 3) (list 4 5 6))',
  '(fold f 0 (list 1 2 3))',
  '(fold-left f 0 (list 1 2 3))',
  '(fold-right f 0 (list 1 2 3))',
  '(reduce f (list 1 2 3 4))',
  '(reduce-left f (list 1 2 3 4))',
  '(reduce-right f (list 1 2 3 4))',
  '(vector-map f (vector 1 2) (vector 3 4))',
]

describe('a traced run does what the program does', () => {
  /** A program that calls `call` and also gives the calls made to `f`. */
  const logged = (call: string, params: string, body: string) => `
(define log (ref null))
(define f (lambda (${params})
  (begin (ref-set! log (cons (list ${params}) (deref log))) ${body})))
(define result ${call})
(list result (deref log))`

  test.each([
    ...UNARY.map((c) => [c, logged(c, 'x', '(odd? x)')]),
    ...BINARY.map((c) => [c, logged(c, 'x y', '(- (* 2 x) y)')]),
  ])('%s: the same value, from the same calls in order', async (_, src) => {
    const traced = await reductionTrace(src)
    // It did unfold: with the call as one step, there are six in all.
    expect(traced.length).toBeGreaterThan(8)
    expect([traced.at(-1)]).toEqual(await runProgram(src))
  })

  test.each([
    // The function fails, inside it and at a native.
    '(map (lambda (x) (sqrt x)) (list 1 "a"))',
    '(map sqrt (list 1 "a"))',
    '(fold + 0 (list 1 "a"))',
    '(|> "a" sqrt sqrt)',
    '((compose sqrt sqrt) "a")',
    '(map (lambda () 1) (list 1))',
    // It gives something that is not a boolean.
    '(filter sqrt (list 1))',
    // The call itself is wrong, and so does not unfold.
    '(map 5 (list 1))',
    '(map sqrt 5)',
    '(map + (list 1 2) (list 1))',
    '(andmap < (list 1 2) (list 2))',
    '(reduce + null)',
    '(reduce-right + null)',
    '(filter odd?)',
    '((compose sqrt sqrt) 1 2)',
  ])('%s: the same error at the same place', async (src) => {
    const [plain] = await runProgram(src)
    expect(plain).toContain('Runtime error')
    // The calls named under the message may differ: the trace has got further
    // into the one that failed.
    const message = (s: string | undefined) => s?.split('\n')[0]
    expect(message((await runProgramTraced(src)).at(-1))).toBe(message(plain))
  })
})

describe('a call that stays one step', () => {
  test("a function of the student's own with a library's name", async () => {
    expect(
      await reductionTrace('(define map (lambda (f l) 5))\n(map sqrt (list 4))'),
    ).toEqual(['(lambda (f l) 5)', '(map sqrt (list 4))', '5'])
  })

  // What the library makes at call time is library code as well, and takes the
  // name it is defined with, so neither says that it is the library's `map`.
  test.each([
    ['(define reduce (Sf*v* fold 10))\n(reduce + (list 1 2 3))', '16'],
    ['(define map (Sfv** map +))\n(map (list 1 2) (list 3 4))', '(list 4 6)'],
    ['(define filter (Sf**v substring 3))\n(filter "abcd" 1)', '"bc"'],
    ['(define |> (l-s + 1))\n(|> 3)', '4'],
  ])('one that the library made, with such a name: %s', async (src, value) => {
    const trace = await reductionTrace(`(import section)\n${src}`)
    expect(trace.slice(-2)).toEqual([src.split('\n')[1], value])
  })

  test('the expression uses the library even where a name is redefined', async () => {
    expect(
      await reductionTrace(
        '(define list (lambda (x) 0))\n(map sqrt (cons 4 null))',
      ),
    ).toEqual([
      '(lambda (x) 0)',
      '(map sqrt (cons 4 null))',
      '(map sqrt (list 4))',
      '(list (sqrt 4))',
      '(list 2)',
    ])
  })

  test('a list that is too long to draw at each step', async () => {
    const n = MAX_UNFOLDED_LENGTH
    const steps = async (call: string) => (await reductionTrace(call)).length
    // The call, its arguments worked out, and the result.
    expect(await steps(`(map sqrt (range ${(n + 1).toString()}))`)).toBe(3)
    expect(await steps(`(fold + 0 (range ${(n + 1).toString()}))`)).toBe(3)
    expect(
      await steps(`(vector-map sqrt (vector-range ${(n + 1).toString()}))`),
    ).toBe(3)
    expect(await steps(`(map sqrt (range ${n.toString()}))`)).toBe(n + 3)
    // What |> passes along is not walked, so its length does not matter.
    expect(
      await reductionTrace(`(|> (range ${(n + 1).toString()}) length sqrt)`),
    ).toHaveLength(4)
  })

  test('one made by an imported file', async () => {
    await fs.saveFile(
      'lib.scm',
      '(define-export roots (lambda (l) (map sqrt l)))\n',
    )
    expect(
      await reductionTrace('(import "lib.scm")\n(roots (list 4))'),
    ).toEqual(['(roots (list 4))', '(list 2)'])
  })

  test('every rule is for a function that only prelude has', () => {
    const names = [
      ...['map', 'vector-map', 'andmap', 'ormap', 'filter', 'vector-filter'],
      ...['fold', 'fold-left', 'fold-right'],
      ...['reduce', 'reduce-left', 'reduce-right', '|>'],
    ]
    for (const [lib, { bindings }] of builtinLibs) {
      const found = names.filter((name) => bindings.has(name))
      expect([lib, found]).toEqual([lib, lib === 'prelude' ? names : []])
    }
  })
})

describe('stepping one statement in the IDE', () => {
  /** The steps the IDE shows for the statement of `src` that starts `at`. */
  async function stepsOf(src: string, at: string, maxSteps?: number) {
    const result = await Scamper.getInstance().traceStatement({
      src,
      cursorLoc: mkLoc(1, 1, src.indexOf(at) + 1),
      err: new SimpleErrorChannel(),
      maxSteps,
    })
    return {
      truncated: result?.truncated,
      steps: result?.steps.map((v) => {
        const exp = traceStepExp(v)
        return exp && expToString(exp)
      }),
    }
  }

  test('its calls unfold', async () => {
    expect(await stepsOf('(map sqrt (list 4))', '(map')).toEqual({
      truncated: false,
      steps: ['(map sqrt (list 4))', '(list (sqrt 4))', '(list 2)'],
    })
  })

  test('those of an earlier statement do not use up its steps', async () => {
    const src = '(define l (map sqrt (range 50)))\n(length l)'
    const { truncated, steps } = await stepsOf(src, '(length', 10)
    expect(truncated).toBe(false)
    expect(steps?.at(-1)).toBe('50')
  })

  test('a function composed by an earlier statement still unfolds', async () => {
    const src = '(define f (compose sqrt abs))\n(f -4)'
    expect((await stepsOf(src, '(f -4)')).steps).toEqual([
      '(f -4)',
      '(sqrt (abs -4))',
      '(sqrt 4)',
      '2',
    ])
  })

  test('and so does one composed by an earlier entry of the REPL', async () => {
    const scamper = Scamper.getInstance()
    const err = new SimpleErrorChannel()
    const session = scamper.startRepl({ out: new DiscardOutput(), err })
    await session.evaluate('(define f (compose sqrt abs))')
    const src = '(f -4)'
    const result = await scamper.traceReplEntry({ src, env: session.env, err })
    session.end()
    expect(result?.steps).toHaveLength(4)
  })
})
