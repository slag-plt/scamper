import { describe, expect, test } from 'vitest'
import * as S from '../../src/scheme/index.js'
import { Fiber } from '../../src/lpm/fiber.js'
import { stepFiberWith } from '../util.js'

// https://github.com/slag-plt/scamper/issues/787
//
// `map` ran about 90 ops per element over one list, 4 of them the student's:
// the rest walked its lists in Scheme -- `lists-cars`, `lists-cdrs` and a
// `some-satisfy?` test on every step -- even for one list. Those helpers are
// now natives, and `map`, `andmap` and `ormap` take a one-list path that calls
// `f` directly.
//
// As in tco-frame-depth (#316), the property is pinned by counting ops rather
// than by timing. Each bound is the measured cost plus about 15%, and is per
// element: the difference between two sizes of the same call, so the fixed
// cost of the call cancels.

/** Ops to run `src`, and the names of every frame that ran one. */
async function run(src: string): Promise<{ ops: number; frames: Set<string> }> {
  const { prog } = await S.compile(src)
  if (prog === undefined) throw new Error('compile produced no program')
  const fiber = new Fiber(prog, S.mkInitialEnv())
  const frames = new Set<string>()
  let ops = 0
  stepFiberWith(fiber, (f) => {
    ops++
    const name = f.currentFrame?.name
    if (name !== undefined) frames.add(name)
  })
  return { ops, frames }
}

/** Ops per element of `mk(n)`, from two sizes. */
async function perElement(mk: (n: number) => string): Promise<number> {
  return ((await run(mk(400))).ops - (await run(mk(200))).ops) / 200
}

describe('map, andmap and ormap walk their lists natively (#787)', () => {
  test.each([
    // [call, bound, measured when written, before #787]
    ['map, one list', (n: number) => `(map (lambda (x) x) (range ${n}))`, 22], // 19, 87
    ['andmap, one list', (n: number) => `(andmap (lambda (x) #t) (range ${n}))`, 20], // 17, 85
    ['ormap, one list', (n: number) => `(ormap (lambda (x) #f) (range ${n}))`, 14], // 12, 85
    ['string-map', (n: number) => `(string-map char-upcase (make-string ${n} #\\a))`, 21], // 18, 86
    ['map, two lists', (n: number) => `(define l (range ${n}))\n(map + l l)`, 26], // 22, 129
    ['andmap, two lists', (n: number) => `(define l (range ${n}))\n(andmap (lambda (x y) #t) l l)`, 25], // 21, 128
  ] as const)('%s costs at most its bound per element', async (_what, mk, bound) => {
    expect(await perElement(mk)).toBeLessThanOrEqual(bound)
  })

  test('a third list costs no more ops than a second', async () => {
    // The per-list work is all native, so it is one op however many lists
    // there are. Before #787 it was 129 ops per element for two and 172 for
    // three.
    const two = await perElement((n) => `(define l (range ${n}))\n(map + l l)`)
    const three = await perElement((n) => `(define l (range ${n}))\n(map + l l l)`)
    expect(three).toBe(two)
  })

  test.each([
    ['(map (lambda (x) x) (range 10))', 'map-onto'],
    ['(andmap (lambda (x) #t) (range 10))', 'andmap-lists'],
    ['(ormap (lambda (x) #f) (range 10))', 'ormap-lists'],
  ])('%s never enters %s', async (src, worker) => {
    // The bounds above are close to what the multi-list walk costs, so this is
    // what pins that one list takes the one-list path.
    expect((await run(src)).frames.has(worker)).toBe(false)
  })

  test('no Scheme helper runs per step', async () => {
    const { frames } = await run('(define l (range 10))\n(map + l l)')
    expect([...frames].filter((n) => ['lists-cars', 'lists-cdrs', 'some-satisfy?'].includes(n)))
      .toEqual([])
  })
})
