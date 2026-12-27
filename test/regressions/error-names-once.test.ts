import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/685
//
// `(substring) substring: start index 9 ...` said the name twice: once as the
// procedure that raised the error, and once from the message, which names
// itself. The message has to, since some places show nothing else: a handler
// is given only the message, and a call inside a library procedure is reported
// under that procedure's name.

const run = (src: string) => runProgram(src, { stripRanges: true, isLibrary: true })

describe('an error says the name of a procedure once (#685)', () => {
  test.each([
    ['(substring "hello" 9 10)', '(substring) start index 9 out of bounds of string'],
    ['(string-ref "abc" 5)', '(string-ref) index 5 out of bounds of string'],
    ['(vector-ref (vector 1 2) 5)', '(vector-ref) index 5 out of bounds of vector'],
    ['(vector-set! (vector 1 2) 5 0)', '(vector-set!) index 5 out of bounds of vector'],
    ['(vector-copy (vector 1 2) 5)', '(vector-copy) start index 5 out of bounds of vector'],
    ['(list-ref (list 1 2) 5)', '(list-ref) index 5 out of bounds of list'],
    ['(string->number "10" 99)', '(string->number) radix 99 is not between 2 and 36'],
    ['(quotient 1 0)', '(quotient) division by zero'],
    ['(/ 1 0)', '(/) division by zero'],
    ['(assoc-ref "x" null)', '(assoc-ref) key "x" not found in association list'],
    ['(digit-value #\\a)', '(digit-value) #\\a is not a decimal digit'],
    ['(hash-ref (make-hash) "a")', '(hash-ref) no value for key "a"'],
  ])('%s', async (call, message) => {
    expect(await run(call)).toEqual([`Runtime error: ${message}`])
  })

  test.each([
    // The procedure called, and the one inside it that complained.
    ['(cadr (list 1))', '(cadr) car: expected a pair or a non-empty list'],
    // The name in Javascript, and the one in Scamper.
    ['((js-var "prelude_makeVector") 1.5 0)', '(prelude_makeVector) make-vector: expected an integer'],
    ['(map + (list 1) (list 1 2))', '(error) map: all lists must have the same length'],
    // The student's own words.
    ['(error "error: no more cards")', '(error) error: no more cards'],
  ])('%s keeps the name in its message', async (call, message) => {
    expect(await run(call)).toEqual([`Runtime error: ${message}`])
  })

  test('a handler is still told which procedure it was', async () => {
    expect(await run(`
      (with-handler (lambda (msg) msg) (lambda () (vector-ref (vector 1 2) 5)))
    `)).toEqual(['"vector-ref: index 5 out of bounds of vector"'])
  })
})
