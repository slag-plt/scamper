import { describe, expect, test } from 'vitest'
import * as U from '../../src/lpm/util.js'
import { runProgram } from '../harness.js'

// Found while fixing https://github.com/slag-plt/scamper/issues/794
//
// `equal?` compared a list by recurring down its tail, a Javascript frame per
// element, so two lists of 20,000 elements reported "Unexpected error in
// Javascript function call: RangeError: Maximum call stack size exceeded".
// `equals` now walks the spine in a loop, as `snapshot` and `valueToString` do.

describe('equal? on lists of 20,000 elements', () => {
  test.each([
    ['equal', '(range 20000)', '#t'],
    ['differing only in the last element', '(append (range 19999) (list -1))', '#f'],
    ['differing only in length', '(range 20001)', '#f'],
  ])('%s', async (_what, other, answer) => {
    // Both ways round, since the shorter list may be either argument.
    expect(await runProgram(`
(define l (range 20000))
(define other ${other})
(equal? l other)
(equal? other l)
`)).toEqual([answer, answer])
  })

  test('as the element another list is searched for', async () => {
    expect(await runProgram('(index-of (range 20000) (list 1 (range 20000)))')).toEqual(['1'])
  })
})

describe('what walking the spine must not change', () => {
  test.each([
    ['a list against null', '(equal? (list 1) null)', '#f'],
    ['a pair against a list', '(equal? (pair 1 null) (list 1))', '#f'],
    ['lists nested in a list', '(equal? (list (list 1 2) 3) (list (list 1 2) 3))', '#t'],
    ['a difference in a nested list', '(equal? (list (list 1 2) 3) (list (list 1 9) 3))', '#f'],
  ])('%s', async (_what, src, answer) => {
    expect(await runProgram(src)).toEqual([answer])
  })

  test('a tail two lists share is equal, though it holds a NaN', () => {
    // NaN equals nothing, itself included, but a value is equal to itself.
    const shared = U.mkList(1, NaN)
    expect(U.equals(U.mkCons(0, shared), U.mkCons(0, shared))).toBe(true)
    expect(U.equals(U.mkList(0, 1, NaN), U.mkList(0, 1, NaN))).toBe(false)
  })

  test("a student's own struct named cons is compared by the fields it has", async () => {
    expect(await runProgram(`
(struct cons (x y))
(equal? (cons 1 2) (cons 1 2))
(equal? (cons 1 2) (cons 1 3))
(equal? (cons 1 2) (cons 3 2))
`)).toEqual(['#t', '#f', '#f'])
  })

  test("a student's own struct with a field named tail is compared by all its fields", async () => {
    expect(await runProgram(`
(struct node (tail value))
(equal? (node 1 2) (node 1 2))
(equal? (node 1 2) (node 3 2))
(equal? (node 1 2) (node 1 3))
(equal? (node (node null 1) 2) (node (node null 9) 2))
`)).toEqual(['#t', '#f', '#f', '#f'])
  })

  test('a value that holds itself still raises rather than looping forever', async () => {
    const out = await runProgram(`
(define r (ref 0))
(define q (ref 0))
(ignore (ref-set! r (list 1 r)))
(ignore (ref-set! q (list 1 q)))
(equal? r q)
`)
    expect(out.at(-1)).toMatch(/Maximum call stack size exceeded/)
  })
})
