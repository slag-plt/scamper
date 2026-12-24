// What a scene looks like, under real headless Chromium: the canvas mock the
// other tests run on paints nothing. Colors keep to 0 and 255, which survive
// the browser's own rounding.
import { beforeAll, beforeEach, describe, expect, test } from 'vitest'
import { localBackend, setBackend } from '../../src/fs'
import { initializeLibs } from '../../src/lib'
import HtmlRenderer from '../../src/lpm/renderers/html.js'
import '../../src/js/scene/renderers/html.js'
import { runProgramValues } from '../harness.js'
import { MockFileSystem } from '../stubs/mock-file-system'
import { runProgram } from './harness.js'

beforeAll(async () => {
  await initializeLibs()
})

const RED = [255, 0, 0, 255]
const BLUE = [0, 0, 255, 255]
const EMPTY = [0, 0, 0, 0]

/** Runs `expr`, which makes a scene, and puts it on a canvas as a page would. */
async function show(expr: string): Promise<HTMLCanvasElement> {
  const [value] = await runProgramValues(`(import image)\n${expr}`)
  const canvas = HtmlRenderer.render(value)
  if (!(canvas instanceof HTMLCanvasElement)) {
    throw new Error('expected a scene')
  }
  return canvas
}

function pixel(canvas: HTMLCanvasElement, x: number, y: number): number[] {
  const ctx = canvas.getContext('2d')
  if (ctx === null) { throw new Error('no canvas context') }
  return Array.from(ctx.getImageData(x, y, 1, 1).data)
}

const square = (size: number, color: string) => `(solid-square ${size.toString()} "${color}")`

describe('placing', () => {
  test('image-at places the top-left corner, and the rest is transparent', async () => {
    const canvas = await show(`(scene 20 10 (list (image-at 5 2 ${square(4, 'red')})))`)
    expect([canvas.width, canvas.height]).toEqual([20, 10])
    expect(pixel(canvas, 5, 2)).toEqual(RED)
    expect(pixel(canvas, 8, 5)).toEqual(RED)
    expect(pixel(canvas, 4, 2)).toEqual(EMPTY)
    expect(pixel(canvas, 9, 5)).toEqual(EMPTY)
  })

  test('image-at/center places the center, of a scene as well', async () => {
    for (const image of [square(4, 'red'), `(scene 4 4 (list (image-at 0 0 ${square(4, 'red')})))`]) {
      const canvas = await show(`(scene 20 10 (list (image-at/center 7 5 ${image})))`)
      expect(pixel(canvas, 5, 3)).toEqual(RED)
      expect(pixel(canvas, 8, 6)).toEqual(RED)
      expect(pixel(canvas, 4, 3)).toEqual(EMPTY)
      expect(pixel(canvas, 9, 6)).toEqual(EMPTY)
    }
  })

  test('image-at/center centers a text, whose size only now is measured', async () => {
    const canvas = await show('(scene 101 41 (list (image-at/center 50.5 20.5 (text "H" 30 "red"))))')
    const { data, width } = canvas.getContext('2d')?.getImageData(0, 0, 101, 41) ?? { data: [], width: 0 }
    const columns = [...Array(width).keys()].filter((x) =>
      [...Array(41).keys()].some((y) => data[(y * width + x) * 4 + 3] > 0),
    )
    expect(columns.length).toBeGreaterThan(5)
    expect(Math.abs(columns[0] - (100 - columns[columns.length - 1]))).toBeLessThanOrEqual(2)
  })

  test('the size of a text does not depend on the text measured before it', async () => {
    // The browser cannot read a font of this size, and uses one of its own.
    const width = async (first: number) => (await runProgram(`
(import image)
(drawing-width (text "hello" ${first.toString()} "black"))
(drawing-width (text "hello" -5 "black"))
`))[1]
    expect(await width(100)).toBe(await width(10))
  })

  test('a position can be a fraction, or negative', async () => {
    const canvas = await show(`(scene 10 10 (list (image-at -2 1.5 ${square(4, 'red')})))`)
    expect(pixel(canvas, 1, 3)).toEqual(RED)
    expect(pixel(canvas, 2, 3)).toEqual(EMPTY)
    // Half covered.
    expect(pixel(canvas, 0, 1)[3]).toBeGreaterThan(100)
    expect(pixel(canvas, 0, 1)[3]).toBeLessThan(155)
  })
})

describe('covering and cutting off', () => {
  test('a later placement covers an earlier one', async () => {
    const canvas = await show(`
(scene 10 10 (list (image-at 0 0 ${square(6, 'red')}) (image-at 3 3 ${square(6, 'blue')})))
`)
    expect(pixel(canvas, 2, 2)).toEqual(RED)
    expect(pixel(canvas, 4, 4)).toEqual(BLUE)
  })

  test('a scene in a scene is cut off at its own edges', async () => {
    const canvas = await show(`
(define inner (scene 4 4 (list (image-at 2 2 ${square(10, 'red')}))))
(scene 20 20 (list (image-at 5 5 inner) (image-at 12 0 ${square(3, 'blue')})))
`)
    expect(pixel(canvas, 7, 7)).toEqual(RED)
    expect(pixel(canvas, 8, 8)).toEqual(RED)
    expect(pixel(canvas, 9, 9)).toEqual(EMPTY)
    // Empty parts of the inner scene show what is behind, and its edges end with it.
    expect(pixel(canvas, 5, 5)).toEqual(EMPTY)
    expect(pixel(canvas, 13, 1)).toEqual(BLUE)
  })
})

describe('on a page', () => {
  test('a scene is a canvas with a description', async () => {
    const canvas = await show(`(scene 10 10 (list (image-at 0 0 ${square(6, 'red')})))`)
    expect(canvas.classList.contains('scamper-canvas')).toBe(true)
    expect(canvas.getAttribute('aria-label')).toBe(
      'a scene with width 10 and height 10 (a solid red square with side 6)',
    )
  })

  test('a scene with no size at all is shown too', async () => {
    const canvas = await show(`(scene 0 0 (list (image-at 0 0 ${square(6, 'red')})))`)
    expect([canvas.width, canvas.height]).toEqual([0, 0])
  })
})

describe('pixels', () => {
  // One color per cell, so that a mistake in the order shows. The colors stay
  // exact because the browser only paints them, and never gives them back.
  const PIXELS = '(vector (rgb 255 0 0) (rgb 0 255 0 128) (rgb 0 0 255 64) (rgb 10 20 30))'

  test('pixels->scene shows each pixel in its place', async () => {
    const canvas = await show(`(pixels->scene ${PIXELS} 2 2)`)
    expect(pixel(canvas, 0, 0)).toEqual(RED)
    expect(pixel(canvas, 1, 0)).toEqual([0, 255, 0, 128])
    expect(pixel(canvas, 0, 1)).toEqual([0, 0, 255, 64])
    expect(pixel(canvas, 1, 1)).toEqual([10, 20, 30, 255])
  })

  test('changing the vector does not change a scene that has been shown', async () => {
    // Shown before and after, so that what the first one kept is used again.
    const values = await runProgramValues(`
(import image)
(define v ${PIXELS})
(define s (pixels->scene v 2 2))
s
(vector-set! v 0 (rgb 0 0 255))
(vector-set! (scene->pixels s) 0 (rgb 0 0 255))
s
`)
    const shown = values.filter((v) => v !== undefined)
    expect(shown).toHaveLength(2)
    for (const value of shown) {
      expect(pixel(HtmlRenderer.render(value) as HTMLCanvasElement, 0, 0)).toEqual(RED)
    }
  })

  test('drawing->scene has the pixels of the drawing on white, edges included', async () => {
    const [same, corner, size] = await runProgram(`
(import image)
(define d (beside (solid-circle 9.5 "red") (rotate 30 (solid-square 7 "blue")) (text "hi" 14 "black")))
(equal? (scene->pixels (drawing->scene d)) (drawing->pixels d))
(scene-get-pixel (drawing->scene d) 0 0)
(= (scene-width (drawing->scene d)) (ceiling (drawing-width d)))
`)
    expect([same, corner, size]).toEqual(['#t', '(rgb 255 255 255 255)', '#t'])
  })

  test('a scene that has to be painted is read the same way', async () => {
    expect(await runProgram(`
(import image)
(define s (scene 3 1 (list (image-at 1 0 (solid-square 1 "red")))))
(scene->pixels s)
(map (lambda (x) (scene-get-pixel s x 0)) (list -1 0 1 2 3))
(scene->pixels (pixel-map (lambda (p) (if (= (rgb-alpha p) 0) (rgb 0 0 255) p)) s))
`)).toEqual([
      '(vector (rgb 0 0 0 0) (rgb 255 0 0 255) (rgb 0 0 0 0))',
      '(list (rgb 0 0 0 0) (rgb 0 0 0 0) (rgb 255 0 0 255) (rgb 0 0 0 0) (rgb 0 0 0 0))',
      '(vector (rgb 0 0 255 255) (rgb 255 0 0 255) (rgb 0 0 255 255))',
    ])
  })
})

describe('image files', () => {
  beforeEach(async () => {
    setBackend(localBackend(await MockFileSystem.create()))
  })

  const SAVED = '(image-save! (drawing->scene (solid-square 4 "red")) "photo.png")'

  test('a loaded photo is a scene, and can be a background or a sprite', async () => {
    const out = await runProgramValues(`
(import image)
${SAVED}
(define photo (image-load "photo.png"))
(scene 12 6 (list (image-at 0 0 photo) (image-at 1 1 (solid-square 1 "blue")) (image-at/center 9 3 photo)))
`)
    const canvas = HtmlRenderer.render(out[1]) as HTMLCanvasElement
    expect(pixel(canvas, 0, 0)).toEqual(RED)
    expect(pixel(canvas, 1, 1)).toEqual(BLUE)
    expect(pixel(canvas, 5, 0)).toEqual(EMPTY)
    expect(pixel(canvas, 7, 1)).toEqual(RED)
    expect(pixel(canvas, 10, 4)).toEqual(RED)
    expect(pixel(canvas, 11, 4)).toEqual(EMPTY)
    expect(canvas.getAttribute('aria-label')).toContain('(a scene with width 4 and height 4 (a picture), ')
  })

  test('a loaded photo is equal to itself, wherever it is placed', async () => {
    expect(await runProgram(`
(import image)
${SAVED}
(define photo (image-load "photo.png"))
(define view (lambda (x) (scene 9 9 (list (image-at x 0 photo)))))
(equal? (view 1) (view 1))
(equal? (view 1) (view 2))
(scene-get-pixel photo 3 3)
(scene->pixels (pixel-map rgb-complement (image-load "photo.png")))
`)).toEqual([
      'void', '#t', '#f', '(rgb 255 0 0 255)',
      `(vector ${Array(16).fill('(rgb 0 255 255 255)').join(' ')})`,
    ])
  })

  test('a scene made of drawings can be saved', async () => {
    expect(await runProgram(`
(import image)
(image-save! (scene 3 2 (list (image-at 1 0 (solid-square 1 "red")))) "made.png")
(scene->pixels (image-load "made.png"))
`)).toEqual([
      'void',
      '(vector (rgb 0 0 0 0) (rgb 255 0 0 255) (rgb 0 0 0 0) (rgb 0 0 0 0) (rgb 0 0 0 0) (rgb 0 0 0 0))',
    ])
  })
})
