import { describe, expect, test } from 'vitest'
import * as L from '../../src/lpm/index.js'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/822
//
// `equal?` recurred into the fields of two values without noticing a pair it was
// already comparing, so two separate values that each contain themselves
// reported "Unexpected error in Javascript function call: RangeError: Maximum
// call stack size exceeded". R7RS (6.1) requires it to answer.

/** Runs `src` and gives the last thing it printed. */
const last = async (src: string) => (await runProgram(src)).at(-1)

describe('equal? on values that contain themselves', () => {
  test.each([
    ['refs', '(ref 0)', '(ref-set! a a)', '(ref-set! b b)'],
    ['vectors', '(vector 1 0)', '(vector-set! a 1 a)', '(vector-set! b 1 b)'],
    ['maps', '(make-hash "k" 1)', '(hash-set! a "me" a)', '(hash-set! b "me" b)'],
    [
      'a ref, list, vector and map inside each other',
      '(ref 0)',
      '(ref-set! a (list 1 (vector 2 {"k" a})))',
      '(ref-set! b (list 1 (vector 2 {"k" b})))',
    ],
  ])('%s', async (_what, make, setA, setB) => {
    expect(await last(`
(define a ${make})
(define b ${make})
(ignore ${setA})
(ignore ${setB})
(equal? a b)
`)).toBe('#t')
  })

  test.each([
    ['before the loop', '(vector 1 0)', '(vector 2 0)'],
    ['after the loop', '(vector 0 0 1)', '(vector 0 0 2)'],
  ])('are not equal if they differ %s', async (_what, a, b) => {
    expect(await last(`
(define a ${a})
(define b ${b})
(ignore (vector-set! a 1 a))
(ignore (vector-set! b 1 b))
(equal? a b)
`)).toBe('#f')
  })

  test('are not equal if only one of them does', async () => {
    expect(await last(`
(define a (ref 0))
(ignore (ref-set! a a))
(equal? a (ref (ref (ref 0))))
`)).toBe('#f')
  })

  test('are equal if they unfold to the same thing, however long each loop is', async () => {
    expect(await last(`
(define a (ref 0))
(ignore (ref-set! a (list 1 a)))
(define b (ref 0))
(ignore (ref-set! b (list 1 (ref (list 1 b)))))
(equal? a b)
`)).toBe('#t')
  })
})

// Found in review. A field that only one struct has was read as void in the
// other, so the answer depended on which came first. Taking values met again as
// equal relies on it not doing so.
test('structs that share a name and not their fields are never equal', async () => {
  expect(await runProgram(`
(define theirs (car (hash->list {"k" 1})))
(struct pair (x y))
(define mine (pair void void))
(equal? mine theirs)
(equal? theirs mine)
(equal? (vector mine theirs) (vector theirs mine))
`)).toEqual(['#f', '#f', '#f'])
})

/** `n` vectors in a ring: each holds its label, then the next vector. */
function ring(n: number, label: (i: number) => L.Value = () => 0): L.Value {
  const cells: L.Value[][] = Array.from({ length: n }, (_, i) => [label(i)])
  cells.forEach((cell, i) => cell.push(cells[(i + 1) % n]))
  return cells[0]
}

/** An `n` by `n` maze: each cell holds the cells beside it. */
function maze(n: number): L.Value {
  const cells: L.Value[][] = Array.from({ length: n * n }, () => [])
  cells.forEach((cell, i) => {
    for (const [dx, dy] of [[1, 0], [0, 1], [-1, 0], [0, -1]]) {
      const x = (i % n) + dx
      const y = Math.floor(i / n) + dy
      cell.push(x >= 0 && x < n && y >= 0 && y < n ? cells[y * n + x] : null)
    }
  })
  return cells[0]
}

describe('equals on larger values with loops', () => {
  test('answers for a loop of 20,000 values', () => {
    expect(L.equals(ring(20000), ring(20000))).toBe(true)
    expect(L.equals(ring(20000, (i) => i), ring(20000, (i) => i % 19999))).toBe(false)
  })

  // There are a million different pairs to meet here, but only 1,999 values.
  test('answers for two long loops of different lengths', () => {
    expect(L.equals(ring(1000), ring(999))).toBe(true)
  })

  test('does not follow every path through a maze', () => {
    expect(L.equals(maze(20), maze(20))).toBe(true)
    expect(L.equals(maze(20), maze(21))).toBe(false)
  })
})
