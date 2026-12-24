import { describe, expect, test } from 'vitest'
import { reductionTrace } from '../harness.js'

// Regression for #319: a reduction trace must step *into* calls to
// user-defined (module/local) functions -- including recursive calls -- while
// still treating imported-library/prelude calls atomically. Previously the
// stepper only rendered when back at the outermost frame, so any non-tail call
// (e.g. the recursive `(factorial n)` inside `(* n ...)`) was skipped: the
// trace jumped straight from `(* 5 (factorial 4))` to `(* 5 24)`.

const FACT =
  '(define factorial\n' +
  '  (lambda (n)\n' +
  '    (if (zero? n) 1 (* n (factorial (- n 1))))))\n' +
  '(factorial 5)'

describe('recursive calls to user functions are stepped into (#319)', () => {
  test('the recursion unfolds instead of jumping over the recursive call', async () => {
    const trace = await reductionTrace(FACT)

    // The recursive call is formed as an argument to `*`...
    expect(trace).toContain('(* 5 (factorial 4))')
    // ...and then stepped *into*: nested unfoldings the old behavior could
    // never produce (it collapsed each call to its value in one jump).
    expect(trace).toContain('(* 5 (* 4 (* 3 (factorial 2))))')
    expect(trace).toContain('(* 5 (* 4 (* 3 (* 2 (* 1 (factorial 0))))))')

    // The specific bug: `(* 5 (factorial 4))` must NOT be followed directly by
    // `(* 5 24)` -- there are intervening steps that reduce `(factorial 4)`.
    const i = trace.indexOf('(* 5 (factorial 4))')
    expect(i).toBeGreaterThanOrEqual(0)
    expect(trace[i + 1]).not.toBe('(* 5 24)')
    expect(trace.at(-1)).toBe('120')
  })
})

describe('imported-library calls stay atomic in traces (#319)', () => {
  test('a library higher-order function reduces in a single step', async () => {
    // `string-map`/`tally` are defined in prelude.scm (Scheme closures), yet a
    // trace steps *over* them: no internal reduction (nor the user callback
    // they drive) is surfaced. `map` and `fold` have a rule to unfold instead
    // (src/scheme/unfold.ts).
    expect(
      await reductionTrace(
        '(define up (lambda (c) (char-upcase c)))\n(string-map up "ab")',
      ),
    ).toEqual(['(lambda (c) (char-upcase c))', '(string-map up "ab")', '"AB"'])

    expect(await reductionTrace('(tally (list 1 2 3) odd?)')).toEqual([
      '(tally (list 1 2 3) odd?)',
      '2',
    ])
  })

  test('a user function is stepped into, but the library call inside it is not', async () => {
    const trace = await reductionTrace(
      '(define shout\n' +
        '  (lambda (s) (string-append (string-map (lambda (c) (char-upcase c)) s) "!")))\n' +
        '(shout "ab")',
    )
    // We enter shout (its body shows), but string-map reduces atomically to a
    // string -- its internals, the `map` it calls among them, never appear.
    expect(trace.slice(1)).toEqual([
      '(shout "ab")',
      '(string-append (string-map (lambda (c) (char-upcase c)) "ab") "!")',
      '(string-append "AB" "!")',
      '"AB!"',
    ])
  })
})
