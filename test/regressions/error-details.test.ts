import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'
import { LoggingChannel, ScamperError } from '../../src/lpm'
import { namedMessage } from '../../src/lpm/named-message'
import Scamper, { initialize } from '../../src/scamper'

await initialize()

// https://github.com/slag-plt/scamper/issues/783
//
// An error said what kind of value it had been given, not which, and said
// nothing about the call it happened in.

/** The errors `src` reports, with everything they carry. */
async function errorsOf(src: string): Promise<ScamperError[]> {
  const errors: ScamperError[] = []
  const run = await Scamper.getInstance().execute({
    src,
    out: new LoggingChannel(false, false),
    err: { report: (e) => errors.push(e) },
    isTracing: false,
  })
  await run?.done
  return errors
}

const callsOf = async (src: string) => (await errorsOf(src)).map((e) => e.calls)

describe('an error shows the value it was given', () => {
  test.each([
    ['(string-length 5)', 'expected a string as the first argument, received 5'],
    ['(string-length "a" )\n(string-upcase (list 1 "b"))', 'expected a string as the first argument, received (list 1 "b")'],
    ['(string-length car)', 'expected a string as the first argument, received [Function: car]'],
    ['(if "yes" 1 2)', 'if: expected a boolean guard, received "yes"'],
    ['(apply + 5)', 'expected a list as the second argument, received 5'],
  ])('%s', async (src, message) => {
    expect((await errorsOf(src)).map((e) => e.message)).toEqual([message])
  })

  test('cut short when it is long', async () => {
    const [e] = await errorsOf('(string-length (range 1000))')
    expect(e.message).toMatch(/received \(list 0 1 2 .*…$/)
    expect(e.message.length).toBeLessThan(300)
  })

  test('to with-handler as well', async () => {
    expect(
      await runProgram('(with-handler (lambda (msg) msg) (lambda () (string-length 5)))'),
    ).toEqual(['"expected a string as the first argument, received 5"'])
  })
})

describe('the first bad argument of a rest parameter is the one reported', () => {
  test.each([
    ['(+ 1 "a")', 'second', '"a"'],
    ['(+ 1 2 3 #t "a")', 'fourth', '#t'],
    ['(apply + (list 1 "a"))', 'second', '"a"'],
    // After fixed parameters...
    ['(< 1 2 "a")', 'third', '"a"'],
  ])('%s', async (src, position, value) => {
    const [e] = await errorsOf(src)
    expect(e.message).toBe(
      `expected a number as the ${position} argument, received ${value}`,
    )
  })

  test("with a predicate of the student's own, after an optional parameter", async () => {
    expect(
      await runProgram(
        `
(define small? (lambda (n) (< n 10)))
;;; (total x [y] & xs) -> number?
;;;   x : number?
;;;   y : number?
;;;   xs : small?
;;; Adds.
(define total (lambda (x y & xs) (apply + x y xs)))
(total 100 200 1 20 30)`,
        { insertContracts: true, stripRanges: true },
      ),
    ).toEqual([
      'Runtime error: (total) expected a small as the fourth argument, received 20',
    ])
  })
})

describe('an error shows the calls it happened in', () => {
  test('its own, and the one that led to it', async () => {
    expect(
      await callsOf('(define shout (lambda (s) (string-append (string-upcase s) "!")))\n(shout 5)'),
    ).toEqual(['in (string-upcase 5), called in (shout 5)'])
  })

  test('the one that led to it, across a tail call', async () => {
    expect(
      await callsOf('(define shout (lambda (s) (string-upcase s)))\n(shout 5)'),
    ).toEqual(['in (string-upcase 5), called in (shout 5)'])
  })

  test('only its own at the top of the program', async () => {
    expect(await callsOf('(string-upcase 5)')).toEqual(['in (string-upcase 5)'])
  })

  test('none where there is none', async () => {
    expect(await callsOf('(if 5 1 2)')).toEqual([undefined])
  })

  test('the function that an error outside a call is in', async () => {
    expect(await callsOf('(define g (lambda (x) (if x 1 2)))\n(g 0)')).toEqual(['in (g 0)'])
  })

  test('the call the student wrote, not one inside the library', async () => {
    expect(
      await callsOf('(define average (lambda (l) (/ (reduce + l) (length l))))\n(average (list 1 "b"))'),
    ).toEqual(['in (reduce + (list 1 "b")), called in (average (list 1 "b"))'])
  })

  test('the student\'s function that a library procedure called', async () => {
    expect(await callsOf('(map (lambda (x) (* x 2)) (list 1 "c"))')).toEqual([
      'in (* "c" 2), called in ((lambda (x) ...) "c")',
    ])
  })

  test('not the call to error itself', async () => {
    expect(
      await callsOf('(define boom (lambda (n) (error "boom")))\n(boom 3)'),
    ).toEqual(['in (boom 3)'])
  })

  test('but a call to error that is itself wrong', async () => {
    expect(await callsOf('(error 5)')).toEqual(['in (error 5)'])
    expect(await callsOf('(error "a" "b")')).toEqual(['in (error "a" "b")'])
  })

  test('for a call that fails later', async () => {
    expect(
      await callsOf('(import file)\n(define load (lambda (f) (with-file f (lambda (s) s))))\n(load "none.txt")'),
    ).toEqual([expect.stringContaining('called in (load "none.txt")')])
  })

  test('cut short when they are long', async () => {
    const [calls] = await callsOf('(define f (lambda (l) (string-length l)))\n(f (range 1000))')
    expect(calls).toMatch(/^in \(string-length \(list 0 1.*, called in \(f \(list 0 1/)
    expect((calls ?? '').length).toBeLessThan(450)
  })
})

// https://github.com/slag-plt/scamper/issues/685 decides who names it.
describe('the message as the IDE words it names the procedure', () => {
  test.each([
    ['expected a list', 'car', 'car: expected a list'],
    ['car: expected a pair', 'cadr', 'car: expected a pair'],
    ['if: expected a boolean guard', undefined, 'if: expected a boolean guard'],
    ['Arity mismatch in function call', 'f', 'f: Arity mismatch in function call'],
    ['No name given: try again', 'error', 'No name given: try again'],
  ])('%s, from %s', (message, source, expected) => {
    expect(namedMessage({ message, source })).toBe(expected)
  })
})
