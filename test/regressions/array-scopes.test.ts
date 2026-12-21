import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// #792 made a scope an array linked to the one around it, where it had been a
// Map. These pin what the Map gave for free.

describe('a name bound twice in one scope means its last binding', () => {
  test.for([
    ['parameters', '((lambda (x x) x) 1 2)'],
    ['a match pattern', '(match (list 1 2) [(cons x (cons x null)) x])'],
    ['nested lets', '(let ([x 1]) (let ([x 2]) x))'],
  ])('%s', async ([, src]) => {
    expect(await runProgram(src)).toEqual(['2'])
  })
})

describe('applying a value that holds a closure', () => {
  test('reports "not a function" with its range, though the closure captured its own scope', async () => {
    // `f` sits in the scope it closes over, so the scope reaches itself.
    const out = await runProgram('(let ([f (lambda (x) x)]) ((list f) 1))')
    expect(out).toHaveLength(1)
    expect(out[0]).toMatch(/^Runtime error \[1:27-1:38\]: Not a function or closure: /)
  })
})
