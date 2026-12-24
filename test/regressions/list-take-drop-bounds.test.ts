import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/681
//
// `list-take`, `list-drop` and `list-tail` promise `0 <= k <= (length l)`, but
// took any other `k` for the nearest end of the list. They report it now, as
// `list-ref` and `substring` do.

const run = (src: string) => runProgram(src, { stripRanges: true })

describe.each(['list-take', 'list-drop', 'list-tail'])('%s (#681)', (f) => {
  test.each([
    ['past the end', '(list 1 2 3)', 4],
    ['far past the end', '(list 1 2 3)', 10],
    ['past the end of the empty list', 'null', 1],
    ['negative', '(list 1 2 3)', -1],
    ['negative, of the empty list', 'null', -1],
  ])('%s', async (_what, l, k) => {
    expect(await run(`(${f} ${l} ${String(k)})`)).toEqual([
      `Runtime error: (${f}) index ${String(k)} out of bounds of list`,
    ])
  })
})

// Unlike an index into the list, a count can be all of it.
test('every count from none to all of the list is fine', async () => {
  expect(await run(`
    (map (lambda (k) (list-take (list 1 2 3) k)) (range 4))
    (map (lambda (k) (list-drop (list 1 2 3) k)) (range 4))
    (map (lambda (k) (list-tail (list 1 2 3) k)) (range 4))
    (list-take null 0)
    (list-drop null 0)
  `)).toEqual([
    '(list null (list 1) (list 1 2) (list 1 2 3))',
    '(list (list 1 2 3) (list 2 3) (list 3) null)',
    '(list (list 1 2 3) (list 2 3) (list 3) null)',
    'null',
    'null',
  ])
})

// Only the message reaches a handler. That of list-drop and list-tail, which are
// one operation, cannot say which of the two it was.
test('what a handler is told', async () => {
  expect(await run(`
    (with-handler (lambda (msg) msg) (lambda () (list-take (list 1 2 3) 4)))
    (with-handler (lambda (msg) msg) (lambda () (list-drop (list 1 2 3) 4)))
  `)).toEqual([
    '"list-take: index 4 out of bounds of list"',
    '"index 4 out of bounds of list"',
  ])
})

// It takes and drops half of the list at each step.
test('sort still works on lists of every small length', async () => {
  expect(await run(`
    (map (lambda (n) (equal? (sort (reverse (range n)) <) (range n))) (range 10))
  `)).toEqual(['(list #t #t #t #t #t #t #t #t #t #t)'])
})
