import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/606
//
// `(quotient 5.5 2)` and `(remainder 5 1.5)` both reported "expected an
// integer, received number", which hid the two things a student needed: that
// a *non-whole* number is what was rejected (an integer is a number too, so
// the message read as a contradiction), and *which* of the two arguments was
// at fault.
//
// Both halves are fixed centrally rather than on these two functions. Every
// "..., received ..." message shows the value (#783), which says it is not
// whole, and contract insertion (src/scheme/contract.ts) appends the offending
// argument's ordinal, uniformly -- including on a unary function, where there
// is nothing to disambiguate. One rule with no exception to explain was judged
// worth the four extra words on the errors students hit most.

describe('a contract names which argument was at fault (#606)', () => {
  test("the issue's four examples name the position and the float", async () => {
    expect(
      await runProgram(
        '(quotient 5.5 2)\n(remainder 5.5 4)\n(quotient 5 1.5)\n(remainder 5 1.5)',
      ),
    ).toEqual([
      'Runtime error [1:1-1:16]: (quotient) expected an integer as the first argument, received 5.5',
      'Runtime error [2:1-2:17]: (remainder) expected an integer as the first argument, received 5.5',
      'Runtime error [3:1-3:16]: (quotient) expected an integer as the second argument, received 1.5',
      'Runtime error [4:1-4:17]: (remainder) expected an integer as the second argument, received 1.5',
    ])
  })

  test('the ordinal counts past the second argument, optionals included', async () => {
    // substring's `end` is an *optional* parameter, so its index is counted
    // from the end of the fixed ones rather than from its own position.
    expect(
      await runProgram('(string-split "a,b" 2)\n(substring "hello" 0 1.5)'),
    ).toEqual([
      'Runtime error [1:1-1:22]: (string-split) expected a string as the second argument, received 2',
      'Runtime error [2:1-2:25]: (substring) expected an integer as the third argument, received 1.5',
    ])
  })

  test('a one-parameter function names the position too', async () => {
    // Uniform: a unary signature has nothing to disambiguate, but saying so
    // costs one phrase and spares the reader a rule with an exception in it.
    expect(await runProgram('(car 5)\n(string-length 5)')).toEqual([
      'Runtime error [1:1-1:7]: (car) expected pair or nonempty-list as the first argument, received 5',
      'Runtime error [2:1-2:17]: (string-length) expected a string as the first argument, received 5',
    ])
  })
})

describe('the value shows what was wrong with it (#606)', () => {
  test('in a contract check', async () => {
    expect(await runProgram('(vector-ref (vector 1 2) 0.5)')).toEqual([
      'Runtime error [1:1-1:29]: (vector-ref) expected an integer as the second argument, received 0.5',
    ])
  })

  test('and in a native check, which contract insertion never touches', async () => {
    expect(await runProgram('(if 5.5 1 2)')).toEqual([
      'Runtime error [1:1-1:12]: if: expected a boolean guard, received 5.5',
    ])
    expect(await runProgram('(list->string (list 1.5))')).toEqual([
      'Runtime error [1:1-1:25]: (list->string) list->string: list contains non-character element: 1.5',
    ])
  })
})
