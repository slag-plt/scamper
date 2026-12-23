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

const CANVAS_BEFORE = [
  'canvas?', 'color?', 'drawing?', 'fill-mode?', 'font?', 'make-canvas',
  'canvas-rectangle!', 'canvas-ellipse!', 'canvas-circle!', 'canvas-text!',
  'canvas-drawing!', 'canvas-path!', 'animate-with', 'canvas-onclick!',
]

const exportsOf = (lib: string): string[] => [...(builtinLibs.get(lib)?.bindings.keys() ?? [])]

describe('what each library provides', () => {
  test('image provides what it did, and what canvas does', () => {
    expect(BEFORE).toHaveLength(163)
    expect(exportsOf('image').sort()).toEqual(
      [...new Set([...BEFORE, ...CANVAS_BEFORE])].sort(),
    )
  })

  test('canvas still provides everything it did', () => {
    expect(exportsOf('canvas')).toEqual(expect.arrayContaining(CANVAS_BEFORE))
  })

  test('color and drawing each stand alone', async () => {
    expect(await runProgram('(import color)\n(color-red "teal")')).toEqual(['0'])
    expect(await runProgram(`
(import drawing)
(drawing-width (square 10 "solid" "red"))
(square 10 "solid" "no such color")
`)).toEqual([
      '10',
      'Runtime error: (square) expected a color as the third argument, received "no such color"',
    ])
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
      'html?', 'image-load', 'image-save!', 'with-image-file',
      'with-image-from-url',
    ])
  })

  test('each procedure is listed under its own library', () => {
    const modulesOf = (name: string) =>
      allEntries().filter((e) => functionDocName(e.doc) === name).map((e) => e.module)
    expect(modulesOf('circle')).toEqual(['drawing'])
    expect(modulesOf('rgb')).toEqual(['color'])
    expect(modulesOf('pixel-map')).toEqual(['canvas'])
    expect(modulesOf('drawing->canvas')).toEqual(['canvas'])
    expect(modulesOf('image-load')).toEqual(['image'])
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
    expect(labels).toEqual(expect.arrayContaining(['img.circle', 'img.rgb', 'img.make-canvas', 'img.image-load']))
    expect(lookupFunctionDoc('(import image img)\nimg.circle', 'img.circle')?.doc).toBe(
      docRegistry().get('drawing')?.get('circle'),
    )
  })
})
