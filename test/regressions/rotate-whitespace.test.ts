import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/786
//
// `rotate` fitted its box around the turned corners of the old box, so whatever
// empty space that box had was turned as if it were part of the picture. It now
// measures the shapes themselves. rotate-whitespace.browser.test.ts checks the
// same boxes against the pixels that are painted.

/** The width and height of `shape`, after running `defines`. */
async function dims (shape: string, defines = ''): Promise<[number, number]> {
  const [width, height] = await runProgram(`
(import image)
${defines}
(drawing-width ${shape})
(drawing-height ${shape})
`)
  return [Number(width), Number(height)]
}

/** Asserts the size of `shape` to a millionth of a pixel. */
async function expectDims (shape: string, width: number, height: number, defines = '') {
  const [w, h] = await dims(shape, defines)
  expect(w).toBeCloseTo(width, 6)
  expect(h).toBeCloseTo(height, 6)
}

const radians = (degrees: number) => degrees * Math.PI / 180

describe('rotate adds no space around a drawing (#786)', () => {
  test('the example from the issue', async () => {
    const defines = `
(define d1 (outlined-square 40 "red" 2))
(define d2 (overlay d1 (rotate -30 d1)))
(define d3 (overlay d1 (rotate -30 d2)))
`
    // Turning a 42-wide square by 30 or by 60 degrees gives the same box, and
    // d3 holds nothing wider.
    const size = 42 * (Math.cos(radians(30)) + Math.sin(radians(30)))
    await expectDims('d2', size, size, defines)
    await expectDims('d3', size, size, defines)
  })

  test('a circle keeps its size however it is turned', async () => {
    await expectDims('(rotate 45 (solid-circle 100 "red"))', 100, 100)
    await expectDims('(rotate 17 (outlined-circle 100 "red" 6))', 106, 106)
  })

  test('an ellipse is measured along its turned axes', async () => {
    const [cos, sin] = [Math.cos(radians(30)), Math.sin(radians(30))]
    await expectDims('(rotate 30 (solid-ellipse 100 40 "red"))',
      Math.hypot(100 * cos, 40 * sin), Math.hypot(100 * sin, 40 * cos))
  })

  test('a triangle is measured by its corners', async () => {
    await expectDims('(rotate 45 (solid-triangle 100 "red"))', 96.5925826, 96.5925826)
    // Turned by 45 degrees, its long edge stands upright: the triangle is as tall
    // as that edge, and half as wide.
    await expectDims('(rotate 45 (solid-right-triangle 100 100 "red"))',
      50 * Math.SQRT2, 100 * Math.SQRT2)
  })

  test('a wedge is measured by its arc and its corners', async () => {
    // Quarter of a circle, turned so that its point faces straight down.
    await expectDims('(rotate -45 (solid-wedge 100 90 "red"))', 100 * Math.SQRT2, 100)
  })

  test('a quarter turn does not cost a fraction of a pixel', async () => {
    expect(await dims('(rotate 90 (solid-rectangle 100 40 "red"))')).toEqual([40, 100])
  })

  test('an empty image adds no space of its own', async () => {
    await expectDims('(rotate 45 (beside/align "top" (overlay) (solid-circle 100 "red")))', 100, 100)
  })
})

describe('space that was asked for is kept (#786)', () => {
  const shapes = [
    '(solid-ellipse 100 40 "red")',
    '(outlined-ellipse 100 40 "red" 5)',
    '(solid-rectangle 100 40 "red")',
    '(outlined-triangle 100 "red" 5)',
    '(outlined-diamond 30 50 "red" 5)',
    '(solid-polygon (list (pair 5 5) (pair 40 10) (pair 20 60)) "red")',
    '(solid-polygon (list) "red")',
    '(outlined-wedge 40 200 "red" 5)',
    '(path 200 150 (list (pair 90 80) (pair 110 70)) "outline" "red" 5)',
    '(beside/align "bottom" (solid-square 20 "red") (solid-circle 50 "blue"))',
    '(above (solid-square 20 "red") (solid-circle 50 "blue"))',
    '(overlay/align "left" "top" (solid-square 20 "red") (solid-circle 50 "blue"))',
    '(overlay/offset -30 10 (solid-square 20 "red") (solid-circle 50 "blue"))',
    '(with-dash (list 4 2) (outlined-square 20 "red" 3))',
    '(overlay)',
  ]
  test.each(shapes)('no turn at all leaves the size of %s alone', async (shape) => {
    const [width, height] = await dims(shape)
    await expectDims(`(rotate 0 ${shape})`, width, height)
  })

  test('a path keeps the size it was given', async () => {
    const path = '(path 100 100 (list (pair 40 50) (pair 60 50)) "solid" "red")'
    await expectDims(`(rotate 45 ${path})`, 100 * Math.SQRT2, 100 * Math.SQRT2)
  })

  test('a transparent shape still takes up its space', async () => {
    const spaced = '(beside (solid-square 20 "red") (solid-square 20 (rgb 0 0 0 0)))'
    await expectDims(`(rotate 90 ${spaced})`, 20, 40)
  })
})

// Seen through `rotate`, whose box depends on where the parts are placed.
test.each([
  ['beside/align', '"left"', '"center"'],
  ['above/align', '"top"', '"middle"'],
  ['overlay/align', '"top" "left"', '"middle" "center"'],
])('%s centers its parts when told %s, which names the other axis', async (align, given, centered) => {
  const turned = (how: string) =>
    `(rotate 45 (${align} ${how} (solid-rectangle 40 10 "red") (solid-rectangle 10 40 "red")))`
  const [width, height] = await dims(turned(centered))
  await expectDims(turned(given), width, height)
})

test('a turn of a turn is described as one turn', async () => {
  expect(await runProgram(`
(import image)
(drawing-description (rotate 30 (rotate 30 (solid-square 20 "red"))))
(drawing-description (rotate 30 (redescribe (rotate 30 (solid-square 20 "red")) "a kite")))
`)).toEqual([
    '"a solid red square with side 20, rotated by 60 degrees"',
    '"a kite, rotated by 30 degrees"',
  ])
})
