import { describe, expect, test } from 'vitest'
import { snapshot } from '../../src/lpm/util.js'
import { runProgram, runProgramValues } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/823
//
// `__proto__` is an ordinary map key, but assigning to it in Javascript runs
// Object.prototype's setter instead of adding a key. So hash-remove, list->hash
// and hash-set! dropped it, as did the copies the IDE draws. If the value was
// itself a map, the result was no longer a map at all, and printed as a blob.
//
// The literal and make-hash never did, since #751: see
// map-notation-matches-input.test.ts.

describe('a "__proto__" key is kept', () => {
  test.each([
    ['hash-set', '(hash-set {"a" 1} "__proto__" 2)', '{"a" 1 "__proto__" 2}'],
    ['hash-remove', '(hash-remove {"__proto__" 1 "a" 2} "a")', '{"__proto__" 1}'],
    ['list->hash', '(list->hash (list (pair "__proto__" 1)))', '{"__proto__" 1}'],
    [
      'list->hash, given the key twice',
      '(list->hash (list (pair "__proto__" 1) (pair "__proto__" 2)))',
      '{"__proto__" 2}',
    ],
  ])('by %s', async (_what, src, printed) => {
    expect(await runProgram(src)).toEqual([printed])
  })

  test('by hash-set!, which can also change it', async () => {
    expect(await runProgram(`
(define h (make-hash))
(hash-set! h "__proto__" 1)
h
(hash-set! h "__proto__" 2)
h
`)).toEqual(['void', '{"__proto__" 1}', 'void', '{"__proto__" 2}'])
  })
})

describe('a map stored under "__proto__" is a value like any other', () => {
  test.each([
    ['hash-remove', '(hash-remove {"__proto__" {"z" 1} "a" 2} "a")'],
    ['list->hash', '(list->hash (list (pair "__proto__" {"z" 1})))'],
  ])('after %s', async (_what, src) => {
    expect(await runProgram(`
(define h ${src})
h
(hash? h)
(hash-keys h)
(hash-ref h "__proto__")
`)).toEqual(['{"__proto__" {"z" 1}}', '#t', '(list "__proto__")', '{"z" 1}'])
  })

  test('after hash-set!', async () => {
    expect(await runProgram(`
(define h (make-hash))
(hash-set! h "__proto__" {"z" 1})
h
(hash? h)
`)).toEqual(['void', '{"__proto__" {"z" 1}}', '#t'])
  })
})

// The output pane, the REPL and the trace window draw such copies.
describe('a snapshot keeps a "__proto__" key', () => {
  test.each([
    ['holding a number', '{"__proto__" 1 "a" 2}'],
    ['holding a map', '{"__proto__" {"z" 1}}'],
    ['in a nested map', '{"k" {"__proto__" {"z" 1}}}'],
  ])('%s', async (_what, src) => {
    const [original] = await runProgramValues(src)
    const copy = snapshot(original)
    expect(copy).not.toBe(original)
    // Compared as entries: toEqual does not look at a key named `__proto__`.
    expect(entries(copy)).toEqual(entries(original))
    expect(Object.getPrototypeOf(copy)).toBe(Object.prototype)
  })
})

/** The keys and values of `v`, and of every map inside it, as nested arrays. */
function entries(v: unknown): unknown {
  return typeof v === 'object' && v !== null
    ? Object.entries(v).map(([k, x]) => [k, entries(x)])
    : v
}
