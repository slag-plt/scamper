import { describe, expect, test } from 'vitest'
import { builtinLibs, docRegistry, libraryIncludes } from '../../src/lib'
import { behindContracts } from '../../src/lpm'
import { allEntries, moduleEntries } from '../../src/app/docs/modules'
import { searchByName } from '../../src/app/docs/search'
import { functionDocName } from '../../src/scheme/docstring/render'
import { completionsFor } from '../../src/app/web/codemirror/lsp/completion'
import { lookupFunctionDoc } from '../../src/app/web/codemirror/lsp/docs'
import { runProgram } from './harness.js'

// #845: the `image` library became `color`, `drawing`, `canvas` and `image`,
// and importing `image` still provides all four.

/** Everything `(import image)` provided before the split, written out so that no change to a library can change it. */
const BEFORE = `
  canvas? html? color? rgb-component? rgba-component? rgb? rgb rgb-red
  rgb-green rgb-blue rgb-alpha rgb-distance color-name? all-color-names
  find-colors rgb->string color->string component->hex hex->component rgb->hex
  color->hex hex->rgb hsv? hsv hsv-hue hsv-saturation hsv-value hsv-alpha
  hsv-complement rgb-hue rgb-saturation rgb-value rgb->hsv hsv->string
  color-name->rgb color->rgb color->list color-red color-green color-blue
  color-alpha color-equal? transparent rgb->color-name color->color-name
  describe-color hsv->rgb rgb-darker rgb-lighter rgb-redder rgb-bluer
  rgb-greener rgb-complement rgb-pseudo-complement rgb-greyscale
  rgb-phaseshift rgb-rotate-components rgb-thin rgb-thicken rgb-add
  rgb-subtract rgb-average font? font drawing? fill-mode? ellipse circle
  rectangle square triangle isosceles-triangle path beside beside/align above
  above/align overlay overlay/align overlay/offset rotate with-dash text
  solid-square outlined-square solid-rectangle outlined-rectangle solid-circle
  outlined-circle solid-ellipse outlined-ellipse solid-triangle
  outlined-triangle solid-isosceles-triangle outlined-isosceles-triangle
  polygon solid-polygon outlined-polygon diamond solid-diamond
  outlined-diamond wedge solid-wedge outlined-wedge right-triangle
  solid-right-triangle outlined-right-triangle equilateral-triangle
  solid-equilateral-triangle outlined-equilateral-triangle ellipse? circle?
  rectangle? square? isosceles-triangle? equilateral-triangle? polygon?
  diamond? right-triangle? wedge? solid? outlined? ellipse-width
  ellipse-height circle-diameter rectangle-width rectangle-height square-side
  isosceles-triangle-width isosceles-triangle-height equilateral-triangle-edge
  right-triangle-width right-triangle-height diamond-width diamond-height
  polygon-points wedge-radius wedge-angle image-description describe-image
  redescribe image-width image-height image-color image-recolor drawing-width
  drawing-height drawing-color drawing-recolor drawing->pixels drawing->canvas
  with-image-file image-load image-save! with-image-from-url pixel-map
  canvas-get-pixel pixels? canvas->pixels pixels->canvas canvas-set-pixels!
  canvas-width canvas-height
`.trim().split(/\s+/)

/** Six names that sounded general but took only a drawing. */
const RETIRED = [
  'image-width', 'image-height', 'image-color', 'image-recolor',
  'image-description', 'describe-image',
]

/** What the split added, beside what `canvas` already had. */
const ADDED = [
  'image?', 'image->pixels', 'drawing-description', 'color->hsv', 'color-hue',
  'color-saturation', 'color-value', 'color-complement',
]

/** What scenes replaced (#846). */
const RETIRED_CANVAS = [
  'drawing->canvas', 'canvas-get-pixel', 'canvas->pixels', 'pixels->canvas',
  'canvas-set-pixels!',
]

/** What scenes added. */
const SCENE = [
  'scene?', 'placement?', 'scene', 'image-at', 'image-at/center',
  'scene-width', 'scene-height', 'scene-placements', 'drawing->scene',
  'pixels->scene', 'scene->pixels', 'scene-get-pixel',
]

const CANVAS_BEFORE = [
  'canvas?', 'color?', 'drawing?', 'fill-mode?', 'font?', 'make-canvas',
  'canvas-rectangle!', 'canvas-ellipse!', 'canvas-circle!', 'canvas-text!',
  'canvas-drawing!', 'canvas-path!', 'animate-with', 'canvas-onclick!',
]

const exportsOf = (lib: string): string[] => [...(builtinLibs.get(lib)?.bindings.keys() ?? [])]

describe('what each library provides', () => {
  test('image provides what it did, less the retired names and plus the new ones', () => {
    expect(BEFORE).toHaveLength(163)
    const kept = BEFORE.filter((name) => ![...RETIRED, ...RETIRED_CANVAS].includes(name))
    expect(exportsOf('image').sort()).toEqual(
      [...new Set([...kept, ...ADDED, ...SCENE, ...CANVAS_BEFORE])].sort(),
    )
  })

  test('canvas still provides everything it did', () => {
    expect(exportsOf('canvas')).toEqual(expect.arrayContaining(CANVAS_BEFORE))
  })

  test('color and drawing each stand alone', async () => {
    expect(await runProgram('(import color)\n(color-hue "teal")')).toEqual(['180'])
    expect(await runProgram(`
(import drawing)
(drawing-width (square 10 "solid" "red"))
(square 10 "solid" "no such color")
`)).toEqual([
      '10',
      'Runtime error: (square) expected a color as the third argument, received "no such color"',
    ])
  })

  test('a retired name is not found', async () => {
    for (const name of [...RETIRED, ...RETIRED_CANVAS]) {
      expect(await runProgram(`(import image)\n${name}`)).toEqual([
        `Runtime error: Variable not found: ${name}`,
      ])
    }
  })

  // The merged library resolves its names in one place, so a private helper of
  // one must not mean something else in another.
  test('no two of the merged libraries disagree on a name, private ones included', () => {
    const found = new Map<string, unknown>()
    const differing: string[] = []
    for (const lib of [...(libraryIncludes.get('image') ?? []), 'image']) {
      for (const [name, v] of builtinLibs.get(lib)?.allBindings ?? []) {
        const value = behindContracts(v)
        if (found.has(name) && found.get(name) !== value) {
          differing.push(name)
        }
        found.set(name, value)
      }
    }
    expect(differing).toEqual([])
  })
})

describe('the documentation', () => {
  test('image lists only what it defines itself', () => {
    expect([...moduleEntries('image').keys()].sort()).toEqual([
      'html?', 'image->pixels', 'image-load', 'image-save!', 'image?',
      'with-image-file', 'with-image-from-url',
    ])
  })

  test('each procedure is listed under its own library', () => {
    const modulesOf = (name: string) =>
      allEntries().filter((e) => functionDocName(e.doc) === name).map((e) => e.module)
    expect(modulesOf('circle')).toEqual(['drawing'])
    expect(modulesOf('rgb')).toEqual(['color'])
    expect(modulesOf('pixel-map')).toEqual(['scene'])
    expect(modulesOf('drawing->scene')).toEqual(['scene'])
    expect(modulesOf('image?')).toEqual(['image'])
    expect(searchByName('solid-square').matches.map((e) => e.module)).toEqual(['drawing'])
  })

  test('image has the documentation of everything it provides', () => {
    const docs = docRegistry().get('image')
    expect(exportsOf('image').filter((name) => !docs?.has(name))).toEqual([])
    // A predicate that canvas exports too is described as its own library does.
    expect(docs?.get('color?')).toBe(docRegistry().get('color')?.get('color?'))
  })

  test('a qualified import finds and completes included names', async () => {
    const src = '(import image img)\n(img.circ'
    const labels = (await completionsFor(src, src.length)).map((i) => i.label)
    expect(labels).toEqual(expect.arrayContaining(['img.circle', 'img.rgb', 'img.make-canvas', 'img.image?']))
    expect(lookupFunctionDoc('(import image img)\nimg.circle', 'img.circle')?.doc).toBe(
      docRegistry().get('drawing')?.get('circle'),
    )
  })
})

describe('image procedures take every kind of image', () => {
  test('image? is a drawing, a scene or a vector of pixels', async () => {
    expect(await runProgram(`
(import image)
(image? (circle 10 "solid" "red"))
(image? (beside (circle 10 "solid" "red") (circle 10 "solid" "red")))
(image? (scene 2 2 null))
(image? (vector (rgb 1 2 3)))
(map image? (list 5 "red" #t null void (rgb 1 2 3) (list (rgb 1 2 3)) (vector 1 2)))
`)).toEqual(['#t', '#t', '#t', '#t', '(list #f #f #f #f #f #f #f #f)'])
  })

  // A drawing's colors are checked in image.browser.test.ts.
  test('image->pixels accepts each of them', async () => {
    expect(await runProgram(`
(import image)
(vector-length (image->pixels (solid-square 3 "red")))
(vector-length (image->pixels (scene 2 5 null)))
(image->pixels (vector (rgb 1 2 3)))
(image->pixels "red")
`)).toEqual([
      '9', '10', '(vector (rgb 1 2 3 255))',
      'Runtime error: (image->pixels) expected an image as the first argument, received "red"',
    ])
  })
})

describe('color procedures take every kind of color', () => {
  test('hue, saturation, value and color->hsv', async () => {
    expect(await runProgram(`
(import color)
(define colors (list "teal" (rgb 0 128 128) (hsv 180 100 50)))
(map color-hue colors)
(map color-saturation colors)
(map color-value colors)
(map color->hsv colors)
`)).toEqual([
      '(list 180 180 180)',
      '(list 100 100 100)',
      '(list 50 50 50)',
      '(list (hsv 180 100 50 255) (hsv 180 100 50 255) (hsv 180 100 50 255))',
    ])
  })

  test('color-complement keeps an hsv an hsv, and the alpha component', async () => {
    expect(await runProgram(`
(import color)
(map color-complement (list "teal" (rgb 0 128 128 40) (hsv 180 100 50 40)))
`)).toEqual(['(list (rgb 128 0 0 255) (rgb 128 0 0 40) (hsv 0 100 50 40))'])
  })

  test('they reject anything else', async () => {
    expect(await runProgram('(import color)\n(color-hue 5)\n(color-complement "no such color")')).toEqual([
      'Runtime error: (color-hue) expected a color as the first argument, received 5',
      'Runtime error: (color-complement) expected a color as the first argument, received "no such color"',
    ])
  })
})
