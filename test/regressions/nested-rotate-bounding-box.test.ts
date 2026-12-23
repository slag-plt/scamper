import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/473
//
// `rotate` used to box a drawing by turning the corners of the box it was given,
// so a second turn rotated the first turn's padding as if it were ink: two
// 30-degree turns reported a 134.64 x 126.60 box where a single 60-degree turn
// reports 84.64 x 106.60, and `(rotate 45 (rotate -45 ...))` -- a no-op --
// doubled a 100x100 square to 200x200. The ink stays centred either way, so
// this is margin, not misplacement.

describe('nested rotate boxes like the single equivalent turn (#473)', () => {
  async function dims (shape: string): Promise<[number, number]> {
    const [width, height] = await runProgram(`
(import image)
(drawing-width ${shape})
(drawing-height ${shape})
`)
    return [Number(width), Number(height)]
  }

  // Exact equality, not `toBeCloseTo`: `rotate` measures the shapes under the
  // turns put together, then rounds away the last few digits, so two ways of
  // reaching the same angle give the same numbers.
  test('two 30-degree turns box like one 60-degree turn', async () => {
    const d = '(solid-rectangle 100 40 "red")'
    const [width, height] = await dims(`(rotate 60 ${d})`)
    const [nestedWidth, nestedHeight] = await dims(`(rotate 30 (rotate 30 ${d}))`)
    expect(nestedWidth).toBe(width)
    expect(nestedHeight).toBe(height)
  })

  test('a turn and its inverse leave a square\'s box alone', async () => {
    const [width, height] =
      await dims('(rotate 45 (rotate -45 (solid-square 100 "red")))')
    expect(width).toBe(100)
    expect(height).toBe(100)
  })

  // Two half-turns come to 100.00000000000001 in floating point, since sin(pi)
  // is not quite zero, and the rounding is what brings that back. Asserted
  // exactly on purpose -- toBeCloseTo would not see the drift.
  test('two half-turns leave the box exactly as it was', async () => {
    const [width, height] =
      await dims('(rotate 180 (rotate 180 (solid-rectangle 100 40 "red")))')
    expect(width).toBe(100)
    expect(height).toBe(40)
  })

  // A negative angle names the same turn as its positive counterpart.
  test('a negative sum past a whole turn is still the same turn', async () => {
    const d = '(solid-rectangle 100 40 "red")'
    const [width, height] = await dims(`(rotate 320 ${d})`)
    const [nestedWidth, nestedHeight] = await dims(`(rotate -200 (rotate -200 ${d}))`)
    expect(nestedWidth).toBeCloseTo(width, 9)
    expect(nestedHeight).toBeCloseTo(height, 9)
  })

  // Nor does it matter how many turns there are.
  test('three 20-degree turns box like one 60-degree turn', async () => {
    const d = '(solid-rectangle 100 40 "red")'
    const [width, height] = await dims(`(rotate 60 ${d})`)
    const [nestedWidth, nestedHeight] = await dims(`(rotate 20 (rotate 20 (rotate 20 ${d})))`)
    expect(nestedWidth).toBe(width)
    expect(nestedHeight).toBe(height)
  })

  // beside/above/overlay take their size from their parts' boxes, so an inflated
  // part inflated its parent too.
  test('the padding does not leak into a parent that measured the child', async () => {
    const nested = '(rotate 30 (rotate 30 (solid-rectangle 100 40 "red")))'
    const single = '(rotate 60 (solid-rectangle 100 40 "red"))'
    const [width, height] = await dims(`(beside ${single} (solid-square 10 "blue"))`)
    const [nestedWidth, nestedHeight] = await dims(`(beside ${nested} (solid-square 10 "blue"))`)
    expect(width).toBeCloseTo(94.6410161, 6)
    expect(nestedWidth).toBe(width)
    expect(nestedHeight).toBe(height)
  })
})
