import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/734
//
// A call to a contracted library function is checked natively, and only a
// call that fails its check runs the Scheme wrapper, to report it. These are
// the calls test/libs/contract-parity.test.ts cannot make with a stub target:
// a real Scheme target, a real native, and the paths a call can arrive by.
// Every expected line was recorded from main before the change, ranges
// included: they are the student's own calls, and blaming the right one is
// part of what is pinned.

describe('a natively checked call behaves as the wrapper did (#734)', () => {
  test('a Scheme target whose body fails blames the call inside it', async () => {
    expect(await runProgram('(map car (list 1))')).toEqual([
      'Runtime error [1:1-1:18]: (car) expected pair or nonempty-list as the first argument, received number',
    ])
  })

  test('a Scheme target that runs a bad comparator reports the guard', async () => {
    expect(await runProgram('(sort (list 2 1) (lambda (a b) 5))')).toEqual([
      'Runtime error [1:1-1:34]: if: expected a boolean guard, received number',
    ])
  })

  test('a Scheme target that succeeds', async () => {
    expect(await runProgram('(map (lambda (x) (+ x 1)) (list 1 2))')).toEqual([
      '(list 2 3)',
    ])
  })

  test('a call through apply', async () => {
    const src = `
(apply car (list 5))
(apply + (list 1 "a"))
(apply substring (list "hello" 1))
(apply + (list 1 2 3))`
    expect(await runProgram(src)).toEqual([
      'Runtime error [1:1-1:20]: (car) expected pair or nonempty-list as the first argument, received number',
      'Runtime error [2:1-2:22]: (+) expected every value of v1 to be a number, but at least one was not',
      '"ello"',
      '6',
    ])
  })

  test('a qualified import', async () => {
    const src = `
(import image i)
(i.rgb-red 5)
(i.rgb-red (i.rgb 1 2 3))`
    expect(await runProgram(src)).toEqual([
      'Runtime error [2:1-2:13]: (rgb-red) expected an rgb as the first argument, received number',
      '1',
    ])
  })

  test('with-handler catches a failed check and a failed native alike', async () => {
    const src = `
(with-handler (lambda (msg) (string-append "caught: " msg)) (lambda () (car 5)))
(with-handler (lambda (msg) (string-append "caught: " msg)) (lambda () (substring "abc" 9 10)))`
    expect(await runProgram(src)).toEqual([
      '"caught: expected pair or nonempty-list as the first argument, received number"',
      '"caught: substring: start index 9 out of bounds of string"',
    ])
  })

  test('set-maximum-recursion-depth! still reaches the fiber', async () => {
    const src = `
(set-maximum-recursion-depth! 20)
(define f (lambda (n) (if (zero? n) 0 (+ 1 (f (- n 1))))))
(f 5)
(f 100)`
    expect(await runProgram(src)).toEqual([
      'void',
      '5',
      'Runtime error: Max call stack depth 20 exceeded!',
    ])
  })

  test('a library function passed as a value is still checked', async () => {
    const src = `
(map char-upcase (list #\\a 5))
(define first car)
(first 5)
(|> 5 car)`
    expect(await runProgram(src)).toEqual([
      'Runtime error [1:1-1:30]: (char-upcase) expected a char as the first argument, received number',
      'Runtime error [3:1-3:9]: (car) expected pair or nonempty-list as the first argument, received number',
      'Runtime error [4:1-4:10]: (car) expected pair or nonempty-list as the first argument, received number',
    ])
  })

  test("a native's own error names the function the student called", async () => {
    const src = `
(substring "hello" 9 10)
(/ 1 0)
(list-ref (list 1 2) 5)`
    expect(await runProgram(src)).toEqual([
      'Runtime error [1:1-1:24]: (substring) substring: start index 9 out of bounds of string',
      'Runtime error [2:1-2:7]: (/) /: division by zero',
      'Runtime error [3:1-3:23]: (list-ref) list-ref: index 5 out of bounds of list',
    ])
  })
})
