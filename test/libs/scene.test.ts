// @vitest-environment node
// Scenes are values, so all of this works on the command line, where a
// Gradescope harness runs -- hence the node environment, which has no page.
// What they look like is in scene.browser.test.ts.
import { describe, expect, test } from 'vitest'
import { describeScene, isScene } from '../../src/js/scene/scene'
import { runProgramValues } from '../harness.js'
import { runProgram } from './harness.js'

/** Runs `exprs` after importing the image library, one output per expression. */
const run = (exprs: string) => runProgram(`(import image)\n${exprs}`)

const BALL = `
(define ball (solid-circle 20 "red"))
(define s (scene 200 60 (list (image-at 10 20.5 ball) (image-at/center 100 30 ball))))
`

describe('making a scene', () => {
  test('it prints as the calls that make it', async () => {
    expect(await run(`${BALL} s (scene 5 5 null)`)).toEqual([
      '(scene 200 60 (list (image-at 10 20.5 (ellipse 20 20 "solid" (rgb 255 0 0 255))) ' +
        '(image-at/center 100 30 (ellipse 20 20 "solid" (rgb 255 0 0 255)))))',
      '(scene 5 5 null)',
    ])
  })

  test('scenes with the same size and placements are equal', async () => {
    expect(await run(`${BALL}
(equal? s (scene 200 60 (list (image-at 10 20.5 ball) (image-at/center 100 30 (solid-circle 20 "red")))))
(equal? s (scene 200 61 (scene-placements s)))
(equal? (image-at 1 2 ball) (image-at 1 3 ball))
(equal? (image-at 1 2 ball) (image-at/center 1 2 ball))
`)).toEqual(['#t', '#f', '#f', '#f'])
  })

  test('match and the accessors take one apart', async () => {
    expect(await run(`${BALL}
(list (scene-width s) (scene-height s) (length (scene-placements s)))
(match s [(scene w h placements) (list w h (length placements))])
(map (lambda (p) (match p [(image-at x y i) (list "corner" x y)]
                          [(image-at/center x y i) (list "center" x y)]))
     (scene-placements s))
`)).toEqual(['(list 200 60 2)', '(list 200 60 2)', '(list (list "corner" 10 20.5) (list "center" 100 30))'])
  })

  test('a scene can be placed in a scene', async () => {
    expect(await run('(scene 9 9 (list (image-at -1 2 (scene 5 5 null))))')).toEqual([
      '(scene 9 9 (list (image-at -1 2 (scene 5 5 null))))',
    ])
  })

  test('the predicates', async () => {
    expect(await run(`${BALL}
(map scene? (list s ball (image-at 0 0 ball) 5 null))
(map placement? (list s ball (image-at 0 0 ball) (image-at/center 0 0 s) 5 null))
`)).toEqual(['(list #t #f #f #f #f)', '(list #f #f #t #t #f #f)'])
  })

  // Structs are told apart by name, so the fields are checked too.
  test('a struct named scene that a program defines is not one', async () => {
    expect(await runProgram(`
(import image img)
(struct scene (title actors))
(img.scene? (scene "Act 1" null))
`)).toEqual(['#f'])
    expect(await runProgram(`
(import image img)
(struct scene (width height placements))
(img.scene? (scene 1 2 3))
`)).toEqual(['#f'])
  })
})

describe('arguments that are not right', () => {
  test('each error says what was expected', async () => {
    expect(await run(`
(scene 10 10 (list 5))
(scene 10 10 (circle 5 "solid" "red"))
(scene 1.5 10 null)
(image-at 1 2 "red")
(image-at 1 2 (vector (rgb 1 2 3)))
(image-at/center "a" 2 (scene 5 5 null))
(scene-width (circle 5 "solid" "red"))
`)).toEqual([
      'Runtime error: (scene) expected a list of placements as the third argument, received (list 5)',
      'Runtime error: (scene) expected a list of placements as the third argument, received (ellipse 5 5 "solid" (rgb 255 0 0 255))',
      'Runtime error: (scene) expected a nonnegative-integer as the first argument, received 1.5',
      'Runtime error: (image-at) expected drawing or scene as the third argument, received "red"',
      'Runtime error: (image-at) expected drawing or scene as the third argument, received (vector (rgb 1 2 3 255))',
      'Runtime error: (image-at/center) expected a number as the first argument, received "a"',
      'Runtime error: (scene-width) expected a scene as the first argument, received (ellipse 5 5 "solid" (rgb 255 0 0 255))',
    ])
  })
})

describe('pixels, without a browser', () => {
  const PIXELS = '(define v (vector (rgb 1 2 3) (rgb 4 5 6 7)))\n(define s (pixels->scene v 2 1))'

  test('what goes in comes out, and equal pixels make equal scenes', async () => {
    expect(await run(`${PIXELS}
(scene->pixels s)
(equal? s (pixels->scene (vector (rgb 1 2 3) (rgb 4 5 6 7)) 2 1))
(equal? s (pixels->scene (vector (rgb 1 2 3) (rgb 4 5 6 7)) 1 2))
(map (lambda (x) (scene-get-pixel s x 0)) (list -1 0 1 2))
(scene-get-pixel s 0 1)
`)).toEqual([
      '(vector (rgb 1 2 3 255) (rgb 4 5 6 7))',
      '#t',
      '#f',
      '(list (rgb 0 0 0 0) (rgb 1 2 3 255) (rgb 4 5 6 7) (rgb 0 0 0 0))',
      '(rgb 0 0 0 0)',
    ])
  })

  test('no vector that a program holds can change a scene', async () => {
    expect(await run(`${PIXELS}
(vector-set! v 0 (rgb 9 9 9))
(vector-set! (scene->pixels s) 0 (rgb 9 9 9))
(scene->pixels s)
`)).toEqual(['void', 'void', '(vector (rgb 1 2 3 255) (rgb 4 5 6 7))'])
  })

  // `match` finds any struct by its name, those of a library included.
  test('nor can the vector inside one be changed', async () => {
    const [error, pixels] = await run(`${PIXELS}
(match (car (scene-placements s)) [(bitmap w h source) (vector-set! source 0 (rgb 9 9 9))])
(scene->pixels s)
`)
    expect(error).toContain('Runtime error')
    expect(pixels).toBe('(vector (rgb 1 2 3 255) (rgb 4 5 6 7))')
  })

  // A trace writes out every value at every step, and a photo has many pixels.
  test('it prints without its pixels, which a message still shows', async () => {
    expect(await run(`${PIXELS}\ns\n(rgb-red s)`)).toEqual([
      '(scene 2 1 (list [Picture: 2 by 1]))',
      'Runtime error: (rgb-red) expected an rgb as the first argument, received ' +
        '(scene 2 1 (list (bitmap 2 1 (vector (rgb 1 2 3 255) (rgb 4 5 6 7)))))',
    ])
  })

  test('one pixel of an empty scene is read without making the others', async () => {
    expect(await run('(scene-get-pixel (scene 100000 100000 null) 1 1)')).toEqual(['(rgb 0 0 0 0)'])
  })

  test('pixel-map returns a scene of the same size', async () => {
    expect(await run(`${PIXELS}
(define t (pixel-map (lambda (p) (rgb (rgb-blue p) 0 0)) s))
(list (scene-width t) (scene-height t))
(image->pixels t)
`)).toEqual(['(list 2 1)', '(vector (rgb 3 0 0 255) (rgb 6 0 0 255))'])
  })

  test('an empty scene is transparent, and one of no size has no pixels', async () => {
    expect(await run('(scene->pixels (scene 2 1 null))\n(scene->pixels (pixels->scene (vector) 0 5))'))
      .toEqual(['(vector (rgb 0 0 0 0) (rgb 0 0 0 0))', '(vector)'])
  })

  test('the pixels have to fit the size', async () => {
    expect(await run(`${PIXELS} (pixels->scene v 2 2)`)).toEqual([
      'Runtime error: (error) pixels->scene: expected 4 pixels for a scene of this size, received 2',
    ])
  })

  test('a scene made of drawings says why it has no pixels here', async () => {
    const missing = 'Only a browser can paint the drawings in a scene, so this works on the command line only for a scene made from pixels'
    expect(await run(`
(define s (drawing->scene (solid-square 5 "red")))
s
(scene->pixels s)
(scene-get-pixel s 0 0)
`)).toEqual([
      '(scene 5 5 (list (image-at 0 0 (rectangle 5 5 "solid" (rgb 255 255 255 255))) (image-at 0 0 (rectangle 5 5 "solid" (rgb 255 0 0 255)))))',
      `Runtime error: (scene->pixels) ${missing}`,
      `Runtime error: (scene-get-pixel) ${missing}`,
    ])
  })
})

// A text's size takes a browser to measure, so it waits until it is wanted.
describe('text in a scene, without a browser', () => {
  const TEXT = '(text "Score: 5" 20 "black")'

  test('it can be made, compared and printed, placed either way', async () => {
    expect(await run(`
(define view
  (lambda (n)
    (scene 90 30 (list (image-at/center 45 15 (text (string-append "Score: " (number->string n)) 20 "black"))))))
(view 5)
(equal? (view 5) (view 5))
(equal? (view 5) (view 6))
`)).toEqual([
      '(scene 90 30 (list (image-at/center 45 15 (text "Score: 5" 20 (rgb 0 0 0 255) (font "Arial" "sans-serif" #f #f)))))',
      '#t',
      '#f',
    ])
  })

  test('its description needs no size', async () => {
    expect(await run(`(drawing-description ${TEXT})`)).toEqual(['"the text \\"Score: 5\\" in black"'])
  })

  test.each([
    ['drawing-width', `(drawing-width ${TEXT})`],
    ['drawing-height', `(drawing-height ${TEXT})`],
    ['beside', `(beside ${TEXT} ${TEXT})`],
    ['above', `(above ${TEXT})`],
    ['overlay', `(overlay ${TEXT})`],
    ['overlay/offset', `(overlay/offset 1 1 ${TEXT} ${TEXT})`],
    ['rotate', `(rotate 90 ${TEXT})`],
  ])('%s needs the size, and says what is missing', async (name, expr) => {
    expect(await run(expr)).toEqual([
      `Runtime error: (${name}) This function needs a browser, so it does not work on the command line`,
    ])
  })
})

describe('the alt text of a scene', () => {
  const altText = async (expr: string): Promise<string> => {
    const [value] = await runProgramValues(`(import image)\n${expr}`)
    if (!isScene(value)) { throw new Error('expected a scene') }
    return describeScene(value)
  }

  test('it lists what the scene is made of, nested scenes included', async () => {
    expect(await altText('(scene 30 20 null)')).toBe('an empty scene with width 30 and height 20')
    expect(await altText(`
(scene 30 20 (list (image-at 0 0 (redescribe (solid-square 5 "red") "a hat"))
                   (image-at/center 9 9 (scene 5 5 (list (image-at 0 0 (solid-circle 5 "blue")))))))
`)).toBe(
      'a scene with width 30 and height 20 (a hat, ' +
        'a scene with width 5 and height 5 (a solid blue circle with diameter 5))',
    )
  })

  test('it stops at a few images, and a few levels down', async () => {
    const eight = '(map (lambda (n) (image-at n 0 (redescribe (solid-square 1 "red") "x"))) (range 8))'
    expect(await altText(`(scene 9 9 ${eight})`)).toBe(
      'a scene with width 9 and height 9 (x, x, x, x, x, x, and 2 more)',
    )
    const inside = (scene: string) => `(scene 9 9 (list (image-at 0 0 ${scene})))`
    expect(await altText(inside(inside(`(scene 9 9 ${eight})`)))).toMatch(
      /\(a scene with width 9 and height 9 of 8 images\)\)$/,
    )
  })
})
