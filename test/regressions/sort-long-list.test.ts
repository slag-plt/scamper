import { describe, expect, test } from 'vitest'
import * as S from '../../src/scheme/index.js'
import { Fiber } from '../../src/lpm/fiber.js'
import { runProgram } from '../harness.js'
import { stepFiberWith } from '../util.js'

// https://github.com/slag-plt/scamper/issues/794
//
// `sort` died with "Max call stack depth 10000 exceeded!" on lists longer than
// about 10,000 elements: `sort-merge` consed onto its own recursive call, so
// merging held one live frame per element merged.
//
// As in tco-frame-depth (#316), the property is pinned by watching the frame
// depth rather than by sorting something enormous. Sorting halves its list, so
// the depth may grow by a frame per *doubling*, but never per element.

/** The peak frame depth of running `src`. */
async function peakDepth(src: string): Promise<number> {
  const { prog } = await S.compile(src)
  if (prog === undefined) throw new Error('compile produced no program')
  let peak = 0
  stepFiberWith(new Fiber(prog, S.mkInitialEnv()), (f) => {
    peak = Math.max(peak, f.frames.length)
  })
  return peak
}

/**
 * The numbers 0 to 2n - 1, evens before odds. The last merge alternates
 * between its halves to the very end, which is as deep as a merge can go.
 */
const interleaved = (n: number) => `
(append (map (lambda (i) (* 2 i)) (range ${n.toString()}))
        (map (lambda (i) (+ (* 2 i) 1)) (range ${n.toString()})))`

describe('sort needs no more stack for a longer list (#794)', () => {
  test.each([
    ['sorted', (n: number) => `(range ${(2 * n).toString()})`],
    ['reversed', (n: number) => `(reverse (range ${(2 * n).toString()}))`],
    ['interleaved', interleaved],
  ] as const)('%s: a frame per doubling, not per element', async (_what, mk) => {
    const small = await peakDepth(`(sort ${mk(32)} <)`)
    const large = await peakDepth(`(sort ${mk(256)} <)`)
    // Three doublings, so three more levels of `sort` calling itself.
    expect(large - small).toBeLessThanOrEqual(3)
  })

  test('a list of more than 10,000 elements sorts', async () => {
    expect(await runProgram(`
(define l ${interleaved(5050)})
(andmap = (sort l <) (range 10100))
`)).toEqual(['#t'])
  })
})

describe('what the merge must keep', () => {
  test('sort is stable: elements that tie stay in their original order', async () => {
    expect(await runProgram(`
(define by-key (lambda (p q) (< (car p) (car q))))
(sort (list (pair 1 "a") (pair 0 "b") (pair 1 "c") (pair 0 "d") (pair 1 "e")) by-key)
(sort (list (pair 0 "a") (pair 0 "b") (pair 0 "c") (pair 0 "d")) by-key)
`)).toEqual([
      '(list (pair 0 "b") (pair 0 "d") (pair 1 "a") (pair 1 "c") (pair 1 "e"))',
      '(list (pair 0 "a") (pair 0 "b") (pair 0 "c") (pair 0 "d"))',
    ])
  })

  test('a comparison that fails is blamed on itself, at the call to sort', async () => {
    expect(await runProgram('(sort (list 1 "a") <)')).toEqual([
      'Runtime error [1:1-1:21]: (<) expected a number as the first argument, received string',
    ])
  })
})
