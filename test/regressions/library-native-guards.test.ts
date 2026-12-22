import { describe, expect, test } from 'vitest'
import * as Scheme from '../../src/scheme'
import { CodeOrigin, LoggingChannel } from '../../src/lpm'
import { Fiber } from '../../src/lpm/fiber'
import { runFiberOnScheduler } from '../../src/lpm/run'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/553
//
// The natives a library definition names at top level are reached *behind*
// their contract wrappers (see VarHandler, #476), so the docstring -- which is
// the only type check most natives have -- never runs on those calls. Each one
// now re-narrows its own arguments, in the style prelude_car has used since
// #476: a typed check raising a ScamperError that names the procedure.
//
// `js-var` is exported to user programs (src/lib/index.ts), so `((js-var
// "prelude_minus"))` is legal student code reaching the raw native with no
// contract at all. That is how every guard below is reached, and it is why
// none of this is unreachable code.

/** What the raw native does with `args`, contract and all bypassed. */
function callRaw(native: string, args = ''): Promise<string[]> {
  return runProgram(`((js-var "${native}") ${args})`, { stripRanges: true })
}

describe('#553: each live native re-narrows what its contract narrows', () => {
  test.for([
    // [native, arguments, message, what it did before the guard]
    ['canvas_canvasWidth', '5', 'canvas-width: expected a canvas', 'undefined'],
    ['canvas_canvasHeight', '5', 'canvas-height: expected a canvas', 'undefined'],
    ['canvas_canvasToPixels', '5', 'canvas->pixels: expected a canvas', 'a TypeError from getContext'],
    ['canvas_pixelsToCanvas', '(vector 5) 1 1', 'pixels->canvas: expected a vector of rgb values', 'an all-black, fully transparent canvas'],
    ['canvas_pixelsToCanvas', '(vector) "a" 1', 'pixels->canvas: expected an integer width and height', 'a 0x0 canvas'],
    ['prelude_lt', '"a" "b"', '<: expected numbers', '#t, from Javascript string comparison'],
    ['prelude_leq', '"a" "b"', '<=: expected numbers', '#t'],
    ['prelude_gt', '"b" "a"', '>: expected numbers', '#t'],
    ['prelude_plus', '"a" 1', '+: expected numbers', '"0a1", by string concatenation'],
    ['prelude_minus', '', '-: expected at least 1 argument', 'TypeError: Reduce of empty array'],
    ['prelude_minus', '"a"', '-: expected numbers', 'NaN'],
    ['prelude_div', '', '/: expected at least 1 argument', 'TypeError: Reduce of empty array'],
    ['prelude_length', '5', 'length: expected a list', 'a TypeError, after walking off a non-list'],
    ['prelude_reverse', '5', 'reverse: expected a list', 'a TypeError'],
    ['prelude_append', '5', 'append: expected lists', '5, the argument itself'],
    ['prelude_append', '5 null', 'append: expected lists', 'a TypeError'],
    ['prelude_quotient', '"a" 2', 'quotient: expected numbers', 'NaN'],
    // The fifteen Math.* wrappers (#650). Each handed its argument straight to
    // Math, so anything non-numeric was NaN -- a value that propagates
    // arbitrarily far before anything notices it.
    ['prelude_abs', '"a"', 'abs: expected a number', 'NaN'],
    ['prelude_floor', '"a"', 'floor: expected a number', 'NaN'],
    ['prelude_ceiling', '"a"', 'ceiling: expected a number', 'NaN'],
    ['prelude_truncate', '"a"', 'truncate: expected a number', 'NaN'],
    ['prelude_round', '"a"', 'round: expected a number', 'NaN'],
    ['prelude_sqrt', '"a"', 'sqrt: expected a number', 'NaN'],
    ['prelude_exp', '"a"', 'exp: expected a number', 'NaN'],
    ['prelude_log', '"a"', 'log: expected a number', 'NaN'],
    ['prelude_sin', '"a"', 'sin: expected a number', 'NaN'],
    ['prelude_cos', '"a"', 'cos: expected a number', 'NaN'],
    ['prelude_tan', '"a"', 'tan: expected a number', 'NaN'],
    ['prelude_asin', '"a"', 'asin: expected a number', 'NaN'],
    ['prelude_acos', '"a"', 'acos: expected a number', 'NaN'],
    ['prelude_atan', '"a"', 'atan: expected a number', 'NaN'],
    ['prelude_expt', '"a" 2', 'expt: expected numbers', 'NaN'],
    ['prelude_expt', '2 "a"', 'expt: expected numbers', 'NaN'],
    ['prelude_makeVector', '"3" 0', 'make-vector: expected an integer', 'the empty vector'],
    ['prelude_listTake', '5 1', 'list-take: expected a list', 'a list of voids'],
    ['prelude_listTake', 'null "a"', 'list-take: expected an integer', 'null'],
    // One native behind both list-tail and list-drop, so it names the former
    // whichever binding reached it (#649).
    ['prelude_listTail', '5 1', 'list-tail: expected a list', 'void'],
    ['prelude_listTail', 'null "a"', 'list-tail: expected an integer', 'null'],
    ['prelude_listToVector', '5', 'list->vector: expected a list', 'a TypeError'],
    ['prelude_vectorToList', '"abc"', 'vector->list: expected a vector', 'a list of one-character strings'],
    ['prelude_vectorLength', '"abc"', 'vector-length: expected a vector', '3 -- a string has a length too'],
    ['prelude_vectorRef', '"abc" 1', 'vector-ref: expected a vector', '"b" -- the bounds check passed'],
    ['prelude_vectorRef', '(vector 1 2) "1"', 'vector-ref: expected an integer', '2, indexed by the string'],
    ['prelude_vectorSet', '"abc" 1 5', 'vector-set!: expected a vector', 'void, having written nothing'],
    ['prelude_stringToList', '5', 'string->list: expected a string', 'null'],
    ['prelude_vectorLength', '', 'vector-length: expected a vector', 'a TypeError'],
    ['test_testResultOk', '5', 'test-result-ok: expected a string', 'a result whose name is a number'],
    ['test_testResultErrorExpected', '5 1 2', 'test-result-error-expected: expected a string', 'as above'],
    ['test_testResultErrorExn', '5 1', 'test-result-error-exn: expected a string', 'as above'],
    ['test_testResultErrorGeneric', '"d" 5', 'test-result-error-gen: expected strings', 'as above'],
  ])('%s %s', async ([native, args, message]) => {
    expect(await callRaw(native, args)).toEqual([
      `Runtime error: (${native}) ${message}`,
    ])
  })
})

describe("#787: the natives behind map's walk over several lists", () => {
  // Scheme helpers until #787. Undocumented, so they have no contract wrapper,
  // and Module.registerValue names each native after its binding instead.
  test.for([
    ['prelude_listsCars', '5', '(lists-cars) lists-cars: expected a list of lists'],
    ['prelude_listsCars', '(list null)', '(lists-cars) lists-cars: expected only non-empty lists'],
    ['prelude_listsCdrs', '(list 5)', '(lists-cdrs) lists-cdrs: expected a list of lists'],
    ['prelude_listsCdrs', '(list (list 1) null)', '(lists-cdrs) lists-cdrs: expected only non-empty lists'],
    ['prelude_listsDone', '5', '(lists-done?) lists-done?: expected a list of lists'],
  ])('%s %s', async ([native, args, line]) => {
    expect(await callRaw(native, args)).toEqual([`Runtime error: ${line}`])
  })
})

describe('#553: the guards do not cost the calls that were always right', () => {
  test('the library still works through every guarded native', async () => {
    expect(
      await runProgram(`
(import image)
(import canvas)
(import test)
(sort (list 3 1 2) <)
(vector-map (lambda (x) (+ x 1)) (vector 1 2))
(vector-filter even? (vector 1 2 3 4))
(string-map char-upcase "hi")
(length (string->list "hi"))
(for-range (lambda (i) i) 0 3)
(test-result? (test-case "t" equal? 1 (lambda () 1)))
(canvas? (pixel-map (lambda (p) p) (make-canvas 2 2)))
`),
    ).toEqual([
      '(list 1 2 3)',
      '(vector 2 3)',
      '(vector 2 4)',
      '"HI"',
      '2',
      'void',
      '#t',
      '#t',
    ])
  })
})

/** Runs `src` in a fiber whose frames carry `origin`. See CodeOrigin. */
async function runAsOrigin(src: string, origin: CodeOrigin): Promise<string[]> {
  const { prog, diagnostics } = await Scheme.compile(src.trim())
  expect(diagnostics).toEqual([])
  if (prog === undefined) {
    throw new Error('compile produced no program')
  }
  const out = new LoggingChannel(true)
  await runFiberOnScheduler(new Fiber(prog, Scheme.mkInitialEnv(), origin), {
    out,
    err: out,
  })
  return out.log as string[]
}

describe('#553: the bypass mechanism itself', () => {
  // The guards above are about particular natives. This is about the reason
  // they were needed: a *builtin*-origin frame -- which is what every library
  // definition runs in -- reaches the contract target rather than the wrapper,
  // so the same source answers differently depending on who wrote it.
  test('a builtin-origin frame reaches the native, a user one the contract', async () => {
    // The student's own call: the `vector?` contract turns it away, naming the
    // argument's position. Unchanged by this work.
    expect(await runAsOrigin('(vector-length "abc")', 'user')).toEqual([
      'Runtime error [1:1-1:21]: (vector-length) expected a vector as the first argument, received string',
    ])
    // The same call made from library code skips that check entirely. It
    // answered `3` before this fix -- a wrong value, silently. Now the native's
    // own guard catches it, and says so in its own name.
    expect(await runAsOrigin('(vector-length "abc")', 'builtin')).toEqual([
      'Runtime error: (prelude_vectorLength) vector-length: expected a vector',
    ])
  })

  test('a bypassed call that was always right is still right', async () => {
    expect(await runAsOrigin('(vector-length (vector 1 2 3))', 'builtin')).toEqual(['3'])
  })

  // The guards added in #650 are on the bypass path only. A student's own call
  // is turned away by the contract first, with the message and the position
  // they have always seen -- pinned here so the guard's wording is never
  // mistaken for the one they read.
  test('a math guard does not change what a student sees', async () => {
    expect(await runProgram('(sqrt "a")')).toEqual([
      'Runtime error [1:1-1:10]: (sqrt) expected a number as the first argument, received string',
    ])
    expect(await runProgram('(expt "a" 2)')).toEqual([
      'Runtime error [1:1-1:12]: (expt) expected a number as the first argument, received string',
    ])
  })
})
