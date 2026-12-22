import { describe, expect, test } from 'vitest'
import { mkLoc, mkRange, Range } from '../../src/lpm'
import TextRenderer from '../../src/lpm/renderers/text'
import Scamper, { initialize } from '../../src/scamper'
import { compileRecording } from '../../src/scheme'
import {
  classifyRecordingRun,
  MAX_RECORDED_ROWS,
  RecordedRow,
} from '../../src/scheme/recorder'

await initialize()

/** The range of the `nth` occurrence of `text`; only offsets are compared. */
function rangeIn(src: string, text: string, nth = 0): Range {
  let at = -1
  for (let i = 0; i <= nth; i++) at = src.indexOf(text, at + 1)
  if (at < 0) throw new Error(`"${text}" is not in the source`)
  return mkRange(mkLoc(1, 1, at), mkLoc(1, 1, at + text.length - 1))
}

interface RecordOptions {
  nth?: number
  example?: number
  limitMs?: number
}

/** Highlights `text` in `src`, and runs the recording to its end. */
async function record(src: string, text: string, opts: RecordOptions = {}) {
  const { nth = 0, example = 0, limitMs = 2000 } = opts
  const { recording, diagnostics } = compileRecording(
    src,
    rangeIn(src, text, nth),
    example,
  )
  if (recording === undefined) {
    throw new Error(diagnostics.map((d) => d.message).join('; '))
  }
  const { prog, recorder, range, params, examples } = recording
  const errors = await Scamper.getInstance().runAside(prog, limitMs).done
  return {
    shown: src.slice(range.begin.idx, range.end.idx + 1),
    params,
    examples,
    started: recorder.started,
    end: classifyRecordingRun(recorder, errors),
    rows: recorder.rows(),
  }
}

/** Each row as `args => value`. */
const show = (rows: RecordedRow[]) =>
  rows.map((r) => {
    const args = r.args.map((v) => TextRenderer.render(v)).join(' ')
    const value = r.finished ? TextRenderer.render(r.value) : 'unfinished'
    return `${args} => ${value}`
  })

const messageFor = (src: string, text: string) =>
  compileRecording(src, rangeIn(src, text)).diagnostics.map((d) => d.message)

const factorial = `;;; (factorial n) -> number?
;;;   n : number?
;;; Computes n!
;;; @example (factorial 3) -> 6
;;; @example (factorial 1) -> 1
(define factorial
  (lambda (n)
    (if (zero? n)
        1
        (* n (factorial (- n 1))))))`

describe('recording an expression in a function', () => {
  test('gives one row per call that reached it, in call order', async () => {
    const r = await record(factorial, '(factorial (- n 1))')
    expect(r.shown).toBe('(factorial (- n 1))')
    expect(r.params).toEqual(['n'])
    expect(r.examples).toEqual(['(factorial 3)', '(factorial 1)'])
    expect(show(r.rows)).toEqual(['3 => 2', '2 => 1', '1 => 1'])
    expect(r.rows.map((x) => x.parent)).toEqual([undefined, 0, 1])
    expect(r.end).toEqual({ tag: 'finished' })
  })

  test('can run another of its examples', async () => {
    const r = await record(factorial, '(zero? n)', { example: 1 })
    expect(show(r.rows)).toEqual(['1 => #f', '0 => #t'])
  })

  test("a function's name in a call stands for the call", async () => {
    const r = await record(factorial, 'factorial', { nth: 4 })
    expect(r.shown).toBe('(factorial (- n 1))')
  })

  test('a highlight over several expressions takes the one around them', async () => {
    const r = await record(factorial, 'n 1', { nth: 0 })
    expect(r.shown).toBe('(- n 1)')
  })

  test.each(['define factorial', 'lambda', '(n)'])(
    'highlighting `%s` shows what the function returns',
    async (text) => {
      const r = await record(factorial, text)
      expect(show(r.rows)).toEqual(['3 => 6', '2 => 2', '1 => 1', '0 => 1'])
    },
  )

  test("leaves out the file's own calls", async () => {
    const r = await record(
      `(display "before")\n${factorial}\n(factorial 20)`,
      '(zero? n)',
      { example: 1 },
    )
    expect(r.rows).toHaveLength(2)
  })

  test('notes which call each row came from when recursion branches', async () => {
    const src = `;;; (fib n) -> number?
;;;   n : number?
;;; The nth Fibonacci number.
;;; @example (fib 3) -> 2
(define fib
  (lambda (n)
    (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))`
    const r = await record(src, '(< n 2)')
    expect(show(r.rows)).toEqual([
      '3 => #f',
      '2 => #f',
      '1 => #t',
      '0 => #t',
      '1 => #t',
    ])
    expect(r.rows.map((x) => x.parent)).toEqual([undefined, 0, 1, 1, 0])
  })

  test('notes the call a tail call was made from, though its frame is gone', async () => {
    const src = `;;; (walk t) -> any
;;;   t : any
;;; Visits a tree.
;;; @example (walk (pair (pair 1 2) 3)) -> 0
(define walk
  (lambda (t)
    (if (number? t)
        t
        (begin
          (walk (car t))
          (walk (cdr t))))))`
    const r = await record(src, '(number? t)')
    expect(r.rows.map((row) => row.parent)).toEqual([undefined, 0, 1, 1, 0])
  })

  test('forgets the calls that an error cut short', async () => {
    const src = `;;; (f n) -> any
;;;   n : number?
;;; Fails, and starts over.
;;; @example (f 2) -> 0
(define f
  (lambda (n)
    (cond
      [(= n 0) 0]
      [(= n 1) (car null)]
      [else (with-handler (lambda (e) (f 0)) (lambda () (+ 1 (f 1))))])))`
    const r = await record(src, '(= n 0)')
    expect(r.rows.map((row) => row.args)).toEqual([[2], [1], [0]])
    expect(r.rows.map((row) => row.parent)).toEqual([undefined, 0, 0])
  })

  test('has no rows for a branch that never ran', async () => {
    const src = `;;; (sign n) -> string?
;;;   n : number?
;;; Names the sign of n.
;;; @example (sign 1) -> "positive"
(define sign (lambda (n) (if (< n 0) "negative" "positive")))`
    const r = await record(src, '"negative"')
    expect(r.rows).toEqual([])
    expect(r.started).toBe(true)
    expect(r.end).toEqual({ tag: 'finished' })
  })
})

// Every form with expressions inside it has to be looked into. Each highlights
// one part of a top-level form and names the value that part has.
describe('the parts of each form can be recorded', () => {
  test.each([
    ['an argument', '(+ 1 (* 2 3))', '(* 2 3)', '6'],
    ['a computed head', '((begin (lambda (x) x)) 5)', '(begin', '[Function'],
    ['an if guard', '(if (= 1 1) 2 3)', '(= 1 1)', '#t'],
    ['an if branch', '(if #t (+ 1 1) 3)', '(+ 1 1)', '2'],
    ['an if alternative', '(if #f 2 (+ 1 2))', '(+ 1 2)', '3'],
    ['an if itself', '(if #f 2 3)', 'if', '3'],
    ['an and', '(and #t (= 1 2))', '(= 1 2)', '#f'],
    ['an or', '(or #f (= 1 1))', '(= 1 1)', '#t'],
    ['a begin', '(begin 1 (+ 1 1))', '(+ 1 1)', '2'],
    ['a let binding', '(let ([x (+ 1 2)]) x)', '(+ 1 2)', '3'],
    ['a let body', '(let ([x 1]) (+ x 1))', '(+ x 1)', '2'],
    ['a cond test', '(cond [(= 1 1) 2] [else 3])', '(= 1 1)', '#t'],
    ['a cond body', '(cond [#t (+ 1 1)] [else 3])', '(+ 1 1)', '2'],
    ['a cond else', '(cond [#f 2] [else (+ 1 2)])', '(+ 1 2)', '3'],
    ['a match scrutinee', '(match (+ 1 1) [x 3])', '(+ 1 1)', '2'],
    ['a match branch', '(match 1 [x (+ x 1)])', '(+ x 1)', '2'],
    ['a vector element', '[1 (+ 1 1)]', '(+ 1 1)', '2'],
    ['a map value', '{"a" (+ 1 1)}', '(+ 1 1)', '2'],
  ])('%s', async (_name, src, text, expected) => {
    const r = await record(src, text)
    expect(show(r.rows)).toHaveLength(1)
    expect(show(r.rows)[0]).toContain(` => ${expected}`)
  })
})

describe('the function around the expression', () => {
  const doubled = (fn: string) => `;;; (doubled lst) -> list?
;;;   lst : list?
;;; Doubles every element.
;;; @example (doubled (list 1 2 3)) -> (list 2 4 6)
(define doubled (lambda (lst) (map ${fn} lst)))`

  test('is the innermost one', async () => {
    const r = await record(doubled('(lambda (x) (* x 2))'), '(* x 2)')
    expect(r.params).toEqual(['x'])
    expect(show(r.rows)).toEqual(['1 => 2', '2 => 4', '3 => 6'])
    expect(r.rows.every((x) => x.parent === undefined)).toBe(true)
  })

  test('may be a #(...)', async () => {
    const r = await record(doubled('#(* % 2)'), '(* % 2)')
    expect(r.params).toEqual(['%1'])
    expect(show(r.rows)).toEqual(['1 => 2', '2 => 4', '3 => 6'])
  })

  test('may take a rest parameter', async () => {
    const src = `;;; (total a rest) -> number?
;;;   a : number?
;;;   rest : list?
;;; Adds its arguments up.
;;; @example (total 1 2 3) -> 6
(define total (lambda (a & rest) (+ a (apply + rest))))`
    const r = await record(src, '(apply + rest)')
    expect(r.params).toEqual(['a', 'rest'])
    expect(show(r.rows)).toEqual(['1 (list 2 3) => 5'])
  })
})

describe('recording outside a documented function', () => {
  test('a top-level expression has one row and no arguments', async () => {
    const r = await record('(define k 4)\n(display (+ k 1))', '(+ k 1)')
    expect(r.params).toEqual([])
    expect(r.examples).toEqual([])
    expect(show(r.rows)).toEqual([' => 5'])
  })

  test('a function in a top-level call is recorded as that call runs', async () => {
    const r = await record('(map (lambda (x) (* x x)) (list 1 2))', '(* x x)')
    expect(show(r.rows)).toEqual(['1 => 1', '2 => 4'])
  })

  test('says so when a function has no example', () => {
    expect(messageFor('(define f (lambda (x) (* x x)))', '(* x x)')).toEqual([
      'f needs an @example in its comment, so that there is a call to show values from.',
    ])
  })

  test('says so when nothing there has a value', () => {
    expect(messageFor('(import image)\n(+ 1 2)', 'import')).toEqual([
      'This import has no value to show.',
    ])
    expect(messageFor('(+ 1 2)\n(+ 3 4)', '2)\n(+ 3')).toEqual([
      'Highlight one expression to see its values.',
    ])
  })
})

describe('a recording that does not finish', () => {
  const documented = (body: string, call = '(f 3)') => `;;; (f n) -> number?
;;;   n : number?
;;; Does something with n.
;;; @example ${call} -> 0
(define f (lambda (n) ${body}))`

  test('keeps the rows from before an error', async () => {
    const src = documented('(if (= n 0) (car null) (f (- n 1)))')
    const r = await record(src, '(= n 0)')
    expect(show(r.rows)).toEqual(['3 => #f', '2 => #f', '1 => #f', '0 => #t'])
    expect(r.end.tag).toBe('error')
  })

  test('marks the calls that never produced a value', async () => {
    const src = documented('(if (= n 0) (car null) (f (- n 1)))')
    const r = await record(src, '(f (- n 1))')
    expect(show(r.rows)).toEqual([
      '3 => unfinished',
      '2 => unfinished',
      '1 => unfinished',
    ])
  })

  test('stops once every row is used, even inside a with-handler', async () => {
    const src = documented(
      '(with-handler (lambda (e) 0) (lambda () (f (+ n 1))))',
    )
    const whole = await record(src, 'define f')
    expect(whole.rows).toHaveLength(MAX_RECORDED_ROWS)
    expect(whole.end).toEqual({ tag: 'full' })
  })

  test('stops a loop at the time limit and keeps what it had', async () => {
    const src = `(define spin (lambda (n) (spin n)))\n${documented('(begin (+ n 1) (spin n))')}`
    const r = await record(src, '(+ n 1)', { limitMs: 50 })
    expect(show(r.rows)).toEqual(['3 => 4'])
    expect(r.end).toEqual({ tag: 'timeout' })
  })

  test('lets a loop go on past the depth limit, as it can when run', async () => {
    const src = documented('(if (= n 0) "done" (f (- n 1)))', '(f 20000)')
    const r = await record(src, '"done"')
    expect(show(r.rows)).toEqual(['0 => "done"'])
    expect(r.end).toEqual({ tag: 'finished' })
  })

  test('tells apart a file that failed before its example ran', async () => {
    const r = await record(`${documented('(+ n 1)')}\n(car null)`, '(+ n 1)')
    expect(r.started).toBe(false)
    expect(r.end.tag).toBe('error')
  })

  test('goes on past an error the program handles', async () => {
    const src = documented(
      '(+ (with-handler (lambda (e) 10) (lambda () (car null))) n)',
    )
    const r = await record(src, 'define f')
    expect(show(r.rows)).toEqual(['3 => 13'])
    expect(r.end).toEqual({ tag: 'finished' })
  })
})

test('values are recorded as they were, not as they became', async () => {
  const src = `;;; (fill v) -> any
;;;   v : vector?
;;; Sets the first element.
;;; @example (fill (vector 1 2)) -> 0
(define fill
  (lambda (v)
    (begin
      (vector-ref (begin v) 0)
      (vector-set! v 0 9))))`
  const r = await record(src, '(begin v)')
  expect(show(r.rows)).toEqual(['(vector 1 2) => (vector 1 2)'])
})

test('a vector inside a list is recorded as it was, too', async () => {
  const src = `;;; (fill l) -> any
;;;   l : list?
;;; Sets the first element of the first vector.
;;; @example (fill (list (vector 1 2))) -> 0
(define fill
  (lambda (l)
    (begin
      (length (begin l))
      (vector-set! (car l) 0 9))))`
  const r = await record(src, '(begin l)')
  expect(show(r.rows)).toEqual(['(list (vector 1 2)) => (list (vector 1 2))'])
})
