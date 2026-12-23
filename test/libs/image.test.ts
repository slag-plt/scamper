import { beforeEach, describe, expect, test } from 'vitest'
import * as L from '../../src/lpm'
import { localBackend, setBackend } from '../../src/fs'
import { MockFileSystem } from '../stubs/mock-file-system'
import { runProgram } from './harness.js'
import { image_isReactiveImageFile, image_withImageFile } from '../../src/js/image/image.js'
import { drawing_drawingWidth, drawing_drawingHeight } from '../../src/js/image/drawing.js'

describe('color', () => {
  // N.B., the legacy `color` constructor was retired in #103 -- it was a pure
  // alias for `rgb` whose docstring had never matched it. Its clamping and
  // arity behavior is `rgb`'s, covered by the `rgb` test below.
  test('color is no longer bound', async () => {
    expect(await runProgram('(import image)\n(color 255 0 0 255)')).toEqual([
      'Runtime error: Variable not found: color',
    ])
  })

  test('color?', async () => {
    expect(
      await runProgram(`
(import image)
(color? "red")
(color? (rgb 255 0 0))
(color? (hsv 0 0 0))
(color? "not-a-color-name")
(color? 5)
(color? #t)
`),
    ).toEqual(['#t', '#t', '#t', '#f', '#f', '#f'])
  })

  test('rgb-component?', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-component? 0)
(rgb-component? 255)
(rgb-component? 128)
(rgb-component? -1)
(rgb-component? 256)
(rgb-component? 255.5)
(rgb-component? "abc")
`),
    ).toEqual(['#t', '#t', '#t', '#f', '#f', '#f', '#f'])
  })

  test('rgb?', async () => {
    expect(
      await runProgram(`
(import image)
(rgb? (rgb 1 2 3))
(rgb? (hsv 1 2 3))
(rgb? "red")
(rgb? 5)
(rgb? null)
`),
    ).toEqual(['#t', '#f', '#f', '#f', '#f'])
  })

  test('rgb', async () => {
    expect(
      await runProgram(`
(import image)
(rgb 255 0 0)
(rgb 0 0 0 0)
(rgb 1 2 3 4 5)
`),
    ).toEqual([
      '(rgb 255 0 0 255)',
      '(rgb 0 0 0 0)',
      'Runtime error: (rgb) expected 3 or 4 arguments, received 5',
    ])
  })

  test('rgb failures', async () => {
    expect(
      await runProgram(`
(import image)
(rgb 1 2)
(rgb "x" 0 0)
(rgb 1 2 3 300)
`),
    ).toEqual([
      'Runtime error: (rgb) Arity mismatch in function call: expected at least 3 arguments, got 2',
      'Runtime error: (rgb) expected an rgb-component as the first argument, received string',
      'Runtime error: (rgb) expected every value of a to be an rgb-component, but at least one was not',
    ])
  })

  test('rgb-red', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-red (rgb 10 20 30))
(rgb-red 5)
(rgb-red)
(rgb-red 1 2)
`),
    ).toEqual([
      '10',
      'Runtime error: (rgb-red) expected an rgb as the first argument, received number',
      'Runtime error: (rgb-red) Arity mismatch in function call: expected 1 argument, got 0',
      'Runtime error: (rgb-red) Arity mismatch in function call: expected 1 argument, got 2',
    ])
  })

  test('rgb-green', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-green (rgb 10 20 30))
(rgb-green "x")
`),
    ).toEqual([
      '20',
      'Runtime error: (rgb-green) expected an rgb as the first argument, received string',
    ])
  })

  test('rgb-blue', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-blue (rgb 10 20 30))
(rgb-blue "x")
`),
    ).toEqual([
      '30',
      'Runtime error: (rgb-blue) expected an rgb as the first argument, received string',
    ])
  })

  test('rgb-alpha', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-alpha (rgb 10 20 30 128))
(rgb-alpha (rgb 10 20 30))
(rgb-alpha null)
`),
    ).toEqual([
      '128',
      '255',
      'Runtime error: (rgb-alpha) expected an rgb as the first argument, received null',
    ])
  })

  test('rgb-distance', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-distance (rgb 0 0 0) (rgb 255 255 255))
(rgb-distance (rgb 10 20 30) (rgb 10 20 30))
(rgb-distance (rgb 0 0 0) null)
`),
    ).toEqual([
      '441.6729559300637',
      '0',
      'Runtime error: (rgb-distance) expected an rgb as the second argument, received null',
    ])
  })

  // https://github.com/slag-plt/scamper/issues/251
  // color-name?, find-colors, and color-name->rgb declared their string
  // parameter's contract as `string` instead of `string?`. Fixed in image.scm
  // so the contract layer treats it as the `string?` predicate.
  test('color-name?', async () => {
    expect(
      await runProgram(`
(import image)
(color-name? "red")
(color-name? "RED")
(color-name? "not-a-real-color")
(color-name? 5)
`),
    ).toEqual([
      '#t',
      '#t',
      '#f',
      'Runtime error: (color-name?) expected a string as the first argument, received number',
    ])
  })

  test('find-colors', async () => {
    expect(
      await runProgram(`
(import image)
(find-colors "red")
(find-colors "zzz-no-match")
(find-colors 5)
`),
    ).toEqual([
      '(list "darkred" "indianred" "mediumvioletred" "orangered" "palevioletred" "red")',
      'null',
      'Runtime error: (find-colors) expected a string as the first argument, received number',
    ])
  })

  test('color-name->rgb', async () => {
    expect(
      await runProgram(`
(import image)
(color-name->rgb "red")
(color-name->rgb "not-a-color")
(color-name->rgb 5)
`),
    ).toEqual([
      '(rgb 255 0 0 255)',
      'Runtime error: (color-name->rgb) unknown color name "not-a-color"',
      'Runtime error: (color-name->rgb) expected a string as the first argument, received number',
    ])
  })

  test('all-color-names', async () => {
    expect(
      await runProgram(`
(import image)
(length (all-color-names))
(list-ref (all-color-names) 0)
`),
    ).toEqual(['141', '"aliceblue"'])
  })

  test('hex digits stand for a color, and back', async () => {
    expect(
      await runProgram(`
(import image)
(component->hex 10)
(component->hex 127.6)
(hex->component "0A")
(rgb->hex (rgb 255 128 0 3))
(color->hex "red")
(color->hex (hsv 240 100 100))
(hex->rgb "FF8000")
`),
    ).toEqual(['"0a"', '"80"', '10', '"ff8000"', '"ff0000"', '"0000ff"', '(rgb 255 128 0 255)'])
  })

  test.each([
    ['(hex->component "a")', '(hex->component) expected two hex digits, received "a"'],
    ['(hex->component "zz")', '(hex->component) expected two hex digits, received "zz"'],
    ['(hex->rgb "ff80")', '(hex->rgb) expected six hex digits, received "ff80"'],
    ['(hex->rgb "#ff8000")', '(hex->rgb) expected six hex digits, received "#ff8000"'],
    ['(hex->rgb "ff 000")', '(hex->rgb) expected six hex digits, received "ff 000"'],
  ])('%s is an error', async (call, message) => {
    expect(await runProgram(`(import image)\n${call}`)).toEqual([`Runtime error: ${message}`])
  })

  test('the color- procedures take any kind of color', async () => {
    expect(
      await runProgram(`
(import image)
(color->string "red")
(color->string (hsv 0 100 100 7))
(color->list (rgb 1 2 3 4))
(color->list (hsv 0 100 100 7))
(map (lambda (f) (f (rgb 1 2 3 4))) (list color-red color-green color-blue color-alpha))
(map (lambda (f) (f "orange")) (list color-red color-green color-blue color-alpha))
(color-red "no such color")
`),
    ).toEqual([
      '"(rgb 255 0 0 255)"',
      '"(rgb 255 0 0 7)"',
      '(list 1 2 3 4)',
      '(list 255 0 0 7)',
      '(list 1 2 3 4)',
      '(list 255 165 0 255)',
      'Runtime error: (color-red) expected a color as the first argument, received string',
    ])
  })

  test('color-equal? compares colors in any form, alpha included', async () => {
    expect(
      await runProgram(`
(import image)
(color-equal? "red" (rgb 255 0 0))
(color-equal? (hsv 0 100 100) "RED")
(color-equal? "red" "blue")
(color-equal? "red" (rgb 255 0 0 128))
`),
    ).toEqual(['#t', '#t', '#f', '#f'])
  })

  test('rgb-complement, rgba-component? and transparent', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-complement (rgb 255 0 0 9))
(map rgba-component? (list 0 255 256 -1 1.5 "5"))
transparent
(color-alpha transparent)
`),
    ).toEqual(['(rgb 0 255 255 9)', '(list #t #t #f #f #f #f)', '(rgb 0 0 0 0)', '0'])
  })

  test('rgb->string and hsv->string write the color as code', async () => {
    expect(
      await runProgram(`
(import image)
(rgb->string (rgb 255 0 0))
(rgb->string (rgb 255 0 0 128))
(rgb->string 5)
(hsv->string (hsv 200 50 60))
(hsv->string (hsv 200 50 60 128))
(hsv->string (rgb 255 0 0))
`),
    ).toEqual([
      '"(rgb 255 0 0 255)"',
      '"(rgb 255 0 0 128)"',
      'Runtime error: (rgb->string) expected an rgb as the first argument, received number',
      '"(hsv 200 50 60 255)"',
      '"(hsv 200 50 60 128)"',
      'Runtime error: (hsv->string) expected an hsv as the first argument, received [Struct: rgb]',
    ])
  })

  // hsv? is bound to the hsv constructor (color_hsv) instead of the
  // predicate (color_isHsv) -- calling it tries to construct a struct
  // instead of testing one (github.com/slag-plt/scamper#250).
  test.skip('hsv?')

  test('hsv', async () => {
    expect(
      await runProgram(`
(import image)
(hsv 10 20 30)
(hsv 0 0 0)
(hsv 360 100 100)
(hsv 360 100 100 0)
`),
    ).toEqual([
      '(hsv 10 20 30 255)',
      '(hsv 0 0 0 255)',
      '(hsv 360 100 100 255)',
      '(hsv 360 100 100 0)',
    ])
  })

  test('hsv failures', async () => {
    expect(
      await runProgram(`
(import image)
(hsv 1 2)
(hsv "a" 0 0)
(hsv -1 0 0)
(hsv 361 0 0)
(hsv 0 101 0)
(hsv 0 0 101)
(hsv 0 0 0 256)
`),
    ).toEqual([
      'Runtime error: (hsv) Arity mismatch in function call: expected at least 3 arguments, got 2',
      'Runtime error: (hsv) expected a number as the first argument, received string',
      'Runtime error: (hsv) expected hue to be an angle between 0 and 360, received -1',
      'Runtime error: (hsv) expected hue to be an angle between 0 and 360, received 361',
      'Runtime error: (hsv) expected saturation to be a percentage between 0 and 100, received 101',
      'Runtime error: (hsv) expected value to be a percentage between 0 and 100, received 101',
      'Runtime error: (hsv) expected alpha to be between 0 and 255, received 256',
    ])
  })

  test('rgb-hue', async () => {
    // rgb-hue's own implementation picks a random hue when a color is
    // achromatic (max === min channel), so only chromatic colors give a
    // deterministic answer here.
    expect(
      await runProgram(`
(import image)
(rgb-hue (rgb 255 0 0))
(rgb-hue (rgb 0 255 0))
(rgb-hue (rgb 0 0 255))
(rgb-hue (rgb 255 255 0))
(rgb-hue "x")
`),
    ).toEqual([
      '0',
      '120',
      '240',
      '60',
      'Runtime error: (rgb-hue) expected an rgb as the first argument, received string',
    ])
  })

  test('rgb-saturation', async () => {
    // #259: helper is 100*((max-min)/max) and now receives (min, max) in the
    // correct order. Fully-saturated red -> 100, an achromatic grey -> 0, and
    // (200,100,50) -> 100*((200-50)/200) = 75.
    expect(
      await runProgram(`
(import image)
(rgb-saturation (rgb 255 0 0))
(rgb-saturation (rgb 100 100 100))
(rgb-saturation (rgb 200 100 50))
`),
    ).toEqual(['100', '0', '75'])
  })

  test('rgb-value', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-value (rgb 255 0 0))
(rgb-value (rgb 0 0 0))
(rgb-value (rgb 128 10 10))
`),
    ).toEqual(['100', '0', '50'])
  })

  test('rgb->hsv', async () => {
    expect(
      await runProgram(`
(import image)
(rgb->hsv (rgb 255 0 0))
(rgb->hsv (rgb 0 255 0))
(rgb->hsv (rgb 128 128 128))
(rgb->hsv 5)
`),
    ).toEqual([
      '(hsv 0 100 100 255)',
      '(hsv 120 100 100 255)',
      '(hsv 0 0 50 255)',
      'Runtime error: (rgb->hsv) expected an rgb as the first argument, received number',
    ])
  })

  // Every function below takes an hsv? argument, and its own contract check
  // calls the buggy hsv? binding (github.com/slag-plt/scamper#250, see the
  // hsv? skip above) before running -- so the check itself throws "expected
  // 3 or 4 arguments, received 1" no matter what's passed in, and
  // none of these can succeed right now.
  describe('blocked by #250 (hsv? bound to the hsv constructor)', () => {
    test.skip('hsv-hue')
    test.skip('hsv-saturation')
    test.skip('hsv-value')
    test.skip('hsv-alpha')
    test.skip('hsv-complement')
  })

  // Regression for #265: hsv->rgb routes through the CommonJS colorsys module.
  // With #250's hsv? binding fixed the contract layer is reachable, and with
  // color.ts's default import colorsys resolves -- so the full Scamper-level
  // path converts a fully-saturated red hue back to rgb red. (This runs in the
  // Vite/jsdom tier, which resolves colorsys regardless; the CLI tier in
  // test/apps/cli exercises the Node/tsx path that the import fix actually
  // repaired.)
  test('hsv->rgb', async () => {
    expect(
      await runProgram(`
(import image)
(hsv->rgb (hsv 0 100 100))
(hsv->rgb (hsv 0 100 100 128))
(hsv->rgb 5)
`),
    ).toEqual([
      '(rgb 255 0 0 255)',
      '(rgb 255 0 0 128)',
      'Runtime error: (hsv->rgb) expected an hsv as the first argument, received number',
    ])
  })

  test('rgb-darker', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-darker (rgb 100 100 100))
(rgb-darker (rgb 0 0 0))
(rgb-darker "x")
`),
    ).toEqual([
      '(rgb 84 84 84 255)',
      '(rgb 0 0 0 255)',
      'Runtime error: (rgb-darker) expected an rgb as the first argument, received string',
    ])
  })

  test('rgb-lighter', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-lighter (rgb 100 100 100))
(rgb-lighter (rgb 255 255 255))
`),
    ).toEqual(['(rgb 116 116 116 255)', '(rgb 255 255 255 255)'])
  })

  test('rgb-redder', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-redder (rgb 100 100 100))
(rgb-redder (rgb 0 0 0))
`),
    ).toEqual(['(rgb 132 84 84 255)', '(rgb 32 0 0 255)'])
  })

  test('rgb-bluer', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-bluer (rgb 100 100 100))
(rgb-bluer (rgb 0 0 0))
`),
    ).toEqual(['(rgb 84 84 132 255)', '(rgb 0 0 32 255)'])
  })

  test('rgb-greener', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-greener (rgb 100 100 100))
(rgb-greener (rgb 0 0 0))
`),
    ).toEqual(['(rgb 84 132 84 255)', '(rgb 0 32 0 255)'])
  })

  test('rgb-pseudo-complement', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-pseudo-complement (rgb 0 0 0))
(rgb-pseudo-complement (rgb 255 255 255))
(rgb-pseudo-complement "x")
`),
    ).toEqual([
      '(rgb 255 255 255 255)',
      '(rgb 0 0 0 255)',
      'Runtime error: (rgb-pseudo-complement) expected an rgb as the first argument, received string',
    ])
  })

  test('rgb-greyscale', async () => {
    // #259: the Rec.601 luma weights already sum to 1.0, so the greyscale
    // value is 0.30r + 0.59g + 0.11b (no spurious /3). White -> 255, black ->
    // 0, pure red -> 0.30*255 = 76.5, rounded to 77 since #609.
    expect(
      await runProgram(`
(import image)
(rgb-greyscale (rgb 255 255 255))
(rgb-greyscale (rgb 0 0 0))
(rgb-greyscale (rgb 255 0 0))
`),
    ).toEqual(['(rgb 255 255 255 255)', '(rgb 0 0 0 255)', '(rgb 77 77 77 255)'])
  })

  test('rgb-phaseshift', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-phaseshift (rgb 0 0 0))
(rgb-phaseshift (rgb 200 200 200))
`),
    ).toEqual(['(rgb 128 128 128 255)', '(rgb 72 72 72 255)'])
  })

  test('rgb-rotate-components', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-rotate-components (rgb 1 2 3))
`),
    ).toEqual(['(rgb 2 3 1 255)'])
  })

  test('rgb-thin', async () => {
    // #259: thinning lowers alpha by 32, clamped at 0 (Math.max(0, alpha-32)).
    // 200 -> 168, and 0 stays clamped at 0.
    expect(
      await runProgram(`
(import image)
(rgb-thin (rgb 1 2 3 200))
(rgb-thin (rgb 1 2 3 0))
`),
    ).toEqual(['(rgb 1 2 3 168)', '(rgb 1 2 3 0)'])
  })

  test('rgb-thicken', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-thicken (rgb 1 2 3 200))
(rgb-thicken (rgb 1 2 3 255))
`),
    ).toEqual(['(rgb 1 2 3 232)', '(rgb 1 2 3 255)'])
  })

  test('rgb-add', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-add (rgb 1 2 3) (rgb 4 5 6))
(rgb-add (rgb 250 250 250) (rgb 10 10 10))
(rgb-add (rgb 1 2 3))
`),
    ).toEqual([
      '(rgb 5 7 9 255)',
      '(rgb 255 255 255 255)',
      'Runtime error: (rgb-add) Arity mismatch in function call: expected 2 arguments, got 1',
    ])
  })

  test('rgb-subtract', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-subtract (rgb 4 5 6) (rgb 1 2 3))
(rgb-subtract (rgb 5 5 5) (rgb 10 10 10))
`),
    ).toEqual(['(rgb 3 3 3 255)', '(rgb 0 0 0 255)'])
  })

  test('rgb-average', async () => {
    expect(
      await runProgram(`
(import image)
(rgb-average (rgb 1 2 3) (rgb 4 5 6))
(rgb-average (rgb 0 0 0) (rgb 0 0 0))
`),
    ).toEqual(['(rgb 3 4 5 255)', '(rgb 0 0 0 255)'])
  })
})

describe('font', () => {
  describe('font?', () => {
    test('is true for a value made by font', async () => {
      expect(
        await runProgram(`
(import image)
(font? (font "Arial" "sans-serif" #f #f))
`),
      ).toEqual(['#t'])
    })

    test('is false for non-font values', async () => {
      expect(
        await runProgram(`
(import image)
(font? 5)
(font? "Arial")
(font? (rectangle 10 10 "solid" "red"))
`),
      ).toEqual(['#f', '#f', '#f'])
    })
  })

  describe('font', () => {
    test('constructs a font struct from all four arguments', async () => {
      expect(
        await runProgram(`
(import image)
(font "Arial" "serif" #t #t)
(font "Georgia" "sans-serif" #f #f)
`),
      ).toEqual([
        '(font "Arial" "serif" #t #t)',
        '(font "Georgia" "sans-serif" #f #f)',
      ])
    })

    test('defaults the arguments it is not given', async () => {
      expect(
        await runProgram(`
(import image)
(font "Arial")
(font "Arial" "serif")
(font "Arial" "serif" #t)
`),
      ).toEqual([
        '(font "Arial" "sans-serif" #f #f)',
        '(font "Arial" "serif" #f #f)',
        '(font "Arial" "serif" #t #f)',
      ])
    })
  })
})

// Every color parameter accepts any of the three color representations (#103).
// Before that, shapes declared `color : string?`, so passing an rgb -- the most
// natural thing to write -- failed its contract even though the implementation
// converted it fine via color_colorToRgb.
describe('color parameters accept every color representation', () => {
  test('a name, an rgb, and an hsv all produce the same shape', async () => {
    const red = '(rectangle 10 10 "solid" (rgb 255 0 0 255))'
    expect(
      await runProgram(`
(import image)
(solid-square 10 "red")
(solid-square 10 (rgb 255 0 0))
(solid-square 10 (hsv 0 100 100))
`),
    ).toEqual([red, red, red])
  })

  test('across the shape constructors, not just one', async () => {
    expect(
      await runProgram(`
(import image)
; N.B., ellipse's fill is a boolean while rectangle's is a "solid"/"outline"
; string -- an inconsistency in its own right, but a fill-mode one, not a
; color one, so out of scope here.
(drawing-color (ellipse 10 20 "solid" (rgb 1 2 3)))
(drawing-color (rectangle 10 20 "solid" (hsv 0 0 0)))
(drawing-color (triangle 10 "solid" "red"))
(drawing-color (path 10 10 (list (pair 0 0) (pair 5 5)) "solid" (rgb 4 5 6)))
`),
    ).toEqual([
      '(rgb 1 2 3 255)',
      '(rgb 0 0 0 255)',
      '(rgb 255 0 0 255)',
      '(rgb 4 5 6 255)',
    ])
  })

  test('a value that is no color at all is still rejected', async () => {
    expect(
      await runProgram(`
(import image)
(solid-square 10 5)
(solid-square 10 "not-a-color")
(solid-square 10 (list 255 0 0))
`),
    ).toEqual([
      'Runtime error: (solid-square) expected a color as the second argument, received number',
      'Runtime error: (solid-square) expected a color as the second argument, received string',
      'Runtime error: (solid-square) expected a color as the second argument, received list',
    ])
  })
})

describe('drawing', () => {
  describe('canvas?', () => {
    test('is true for a value made by make-canvas', async () => {
      expect(
        await runProgram(`
(import image)
(import canvas)
(canvas? (make-canvas 10 10))
`),
      ).toEqual(['#t'])
    })

    test('is false for non-canvas values', async () => {
      expect(
        await runProgram(`
(import image)
(canvas? (rectangle 10 10 "solid" "red"))
(canvas? 5)
(canvas? "canvas")
`),
      ).toEqual(['#f', '#f', '#f'])
    })
  })

  describe('html?', () => {
    test('is true for a value made by tag, and for a canvas', async () => {
      expect(
        await runProgram(`
(import image)
(import canvas)
(import html)
(html? (tag "div"))
(html? (make-canvas 10 10))
`),
      ).toEqual(['#t', '#t'])
    })

    test('is false for non-element values', async () => {
      expect(
        await runProgram(`
(import image)
(html? (rectangle 10 10 "solid" "red"))
(html? 5)
`),
      ).toEqual(['#f', '#f'])
    })
  })

  describe('drawing?', () => {
    test('are aliases, true for any drawing', async () => {
      expect(
        await runProgram(`
(import image)
(drawing? (rectangle 10 10 "solid" "red"))
(drawing? (rectangle 10 10 "solid" "red"))
(drawing? (beside (rectangle 10 10 "solid" "red") (circle 10 "solid" "blue")))
`),
      ).toEqual(['#t', '#t', '#t'])
    })

    test('are false for non-drawing values', async () => {
      expect(
        await runProgram(`
(import image)
(drawing? 5)
(drawing? "shape")
(drawing? (font "Arial" "sans-serif" #f #f))
`),
      ).toEqual(['#f', '#f', '#f'])
    })
  })

  describe('ellipse', () => {
    // N.B., the docstring declares `fill` as `boolean?` here (unlike the
    // other shape constructors below, which declare it `string?`), and the
    // contract checker enforces exactly that.
    test('constructs a solid or outlined ellipse', async () => {
      expect(
        await runProgram(`
(import image)
(ellipse 10 20 "solid" "red")
(ellipse 10 20 "outline" "blue")
`),
      ).toEqual([
        '(ellipse 10 20 "solid" (rgb 255 0 0 255))',
        '(ellipse 11 21 "outline" (rgb 0 0 255 255) 1)',
      ])
    })

    test('rejects a non-fill-mode fill or a non-color', async () => {
      // #103: ellipse used to declare `fill : boolean?` -- alone among the seven
      // primitives -- and a boolean matched neither render branch, so the call
      // its own contract demanded drew nothing at all, silently.
      expect(
        await runProgram(`
(import image)
(ellipse 10 20 #t "red")
(ellipse 10 20 "diagonal" "red")
(ellipse 10 20 "solid" 5)
`),
      ).toEqual([
        'Runtime error: (ellipse) expected a fill-mode as the third argument, received boolean',
        'Runtime error: (ellipse) expected a fill-mode as the third argument, received string',
        'Runtime error: (ellipse) expected a color as the fourth argument, received number',
      ])
    })

    test('requires four arguments', async () => {
      expect(
        await runProgram(`
(import image)
(ellipse 10 20 "solid")
`),
      ).toEqual([
        'Runtime error: (ellipse) Arity mismatch in function call: expected at least 4 arguments, got 3',
      ])
    })
  })

  describe('circle', () => {
    test('constructs an ellipse with equal width and height', async () => {
      expect(
        await runProgram(`
(import image)
(circle 10 "solid" "red")
(circle 10 "outline" "blue")
`),
      ).toEqual([
        '(ellipse 10 10 "solid" (rgb 255 0 0 255))',
        '(ellipse 11 11 "outline" (rgb 0 0 255 255) 1)',
      ])
    })

    test('does not validate that diameter is non-negative', async () => {
      expect(
        await runProgram(`
(import image)
(circle -10 "solid" "red")
(circle 0 "solid" "red")
`),
      ).toEqual([
        '(ellipse -10 -10 "solid" (rgb 255 0 0 255))',
        '(ellipse 0 0 "solid" (rgb 255 0 0 255))',
      ])
    })

    test('rejects a non-fill-mode fill', async () => {
      expect(
        await runProgram(`
(import image)
(circle 10 #t "red")
`),
      ).toEqual([
        'Runtime error: (circle) expected a fill-mode as the second argument, received boolean',
      ])
    })
  })

  describe('rectangle', () => {
    test('constructs a solid or outlined rectangle', async () => {
      expect(
        await runProgram(`
(import image)
(rectangle 10 20 "solid" "red")
(rectangle 10 20 "outline" "blue")
`),
      ).toEqual([
        '(rectangle 10 20 "solid" (rgb 255 0 0 255))',
        '(rectangle 11 21 "outline" (rgb 0 0 255 255) 1)',
      ])
    })

    test('rejects a fill that is not "solid" or "outline"', async () => {
      // #103: an arbitrary fill string used to be accepted and stored, and then
      // matched no render branch -- the shape silently did not draw. The
      // fill-mode? contract stops it at the call instead.
      expect(
        await runProgram(`
(import image)
(rectangle 10 20 "diagonal" "red")
(rectangle 10 20 "Solid" "red")
`),
      ).toEqual([
        'Runtime error: (rectangle) expected a fill-mode as the third argument, received string',
        'Runtime error: (rectangle) expected a fill-mode as the third argument, received string',
      ])
    })

    test('rejects a non-numeric width, an unknown color name, or a non-color', async () => {
      expect(
        await runProgram(`
(import image)
(rectangle "a" 20 "solid" "red")
(rectangle 10 20 "solid" "not-a-color")
(rectangle 10 20 "solid" 5)
`),
      ).toEqual([
        'Runtime error: (rectangle) expected a number as the first argument, received string',
        // An unknown name is now caught by the color? contract up front, rather
      // than deep inside color-name->rgb.
      'Runtime error: (rectangle) expected a color as the fourth argument, received string',
        'Runtime error: (rectangle) expected a color as the fourth argument, received number',
      ])
    })
  })

  describe('square', () => {
    test('constructs a rectangle with equal width and height', async () => {
      expect(
        await runProgram(`
(import image)
(square 10 "solid" "red")
`),
      ).toEqual(['(rectangle 10 10 "solid" (rgb 255 0 0 255))'])
    })

    test('requires three arguments', async () => {
      expect(
        await runProgram(`
(import image)
(square 10 "solid")
`),
      ).toEqual([
        'Runtime error: (square) Arity mismatch in function call: expected at least 3 arguments, got 2',
      ])
    })
  })

  describe('triangle', () => {
    test('constructs an equilateral triangle, deriving height from length', async () => {
      expect(
        await runProgram(`
(import image)
(triangle 10 "solid" "red")
`),
      ).toEqual(['(triangle 10 8.660254037844386 "solid" (rgb 255 0 0 255))'])
    })

    test('a zero length is a degenerate, zero-size triangle', async () => {
      expect(
        await runProgram(`
(import image)
(triangle 0 "solid" "red")
`),
      ).toEqual(['(triangle 0 0 "solid" (rgb 255 0 0 255))'])
    })

    test('rejects a non-numeric length', async () => {
      expect(
        await runProgram(`
(import image)
(triangle "a" "solid" "red")
`),
      ).toEqual([
        'Runtime error: (triangle) expected a number as the first argument, received string',
      ])
    })
  })

  describe('isosceles-triangle', () => {
    test('constructs a triangle with independent width and height', async () => {
      expect(
        await runProgram(`
(import image)
(isosceles-triangle 10 20 "solid" "red")
`),
      ).toEqual(['(triangle 10 20 "solid" (rgb 255 0 0 255))'])
    })

    test('rejects a non-numeric height', async () => {
      expect(
        await runProgram(`
(import image)
(isosceles-triangle 10 "a" "solid" "red")
`),
      ).toEqual([
        'Runtime error: (isosceles-triangle) expected a number as the second argument, received string',
      ])
    })
  })

  describe('path', () => {
    test('connects the given points with straight lines', async () => {
      expect(
        await runProgram(`
(import image)
(path 10 10 (list (pair 0 0) (pair 5 5) (pair 10 0)) "solid" "red")
`),
      ).toEqual([
        '(path 10 10 (vector (vector 0 0) (vector 5 5) (vector 10 0)) "solid" (rgb 255 0 0 255))',
      ])
    })

    test('an empty point list is still a valid, empty path', async () => {
      expect(
        await runProgram(`
(import image)
(path 0 0 (list) "solid" "red")
`),
      ).toEqual(['(path 0 0 (vector) "solid" (rgb 255 0 0 255))'])
    })

    test('width and height are recorded as given, independent of the points', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-width (path 100 200 (list (pair 0 0)) "solid" "red"))
(drawing-height (path 100 200 (list (pair 0 0)) "solid" "red"))
`),
      ).toEqual(['100', '200'])
    })

    test('rejects a non-list points argument or a non-numeric dimension', async () => {
      expect(
        await runProgram(`
(import image)
(path 10 10 5 "solid" "red")
(path "a" 10 (list) "solid" "red")
`),
      ).toEqual([
        'Runtime error: (path) expected a list as the third argument, received number',
        'Runtime error: (path) expected a number as the first argument, received string',
      ])
    })
  })

  describe('beside', () => {
    test('sums widths and takes the max height, aligned to center', async () => {
      expect(
        await runProgram(`
(import image)
(beside (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
`),
      ).toEqual([
        '(beside "center" 14 10 (vector (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255))))',
      ])
    })

    test('a single drawing is unaffected', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-width (beside (rectangle 10 10 "solid" "red")))
(drawing-height (beside (rectangle 10 10 "solid" "red")))
`),
      ).toEqual(['10', '10'])
    })

    // 0x0, not the -Infinity height `Math.max()` gives over no drawings: an
    // enclosing `above` sums the heights, so a degenerate one poisoned the
    // whole picture into a 0x0 canvas (#517).
    test('with no drawings, both dimensions are 0', async () => {
      expect(
        await runProgram(`
(import image)
(beside)
`),
      ).toEqual(['(beside "center" 0 0 (vector))'])
    })

    test('rejects a non-image argument', async () => {
      expect(
        await runProgram(`
(import image)
(beside (rectangle 10 10 "solid" "red") "not-a-drawing")
`),
      ).toEqual([
        'Runtime error: (beside) expected every value of d1 to be a drawing, but at least one was not',
      ])
    })
  })

  describe('beside/align', () => {
    test('records the given alignment', async () => {
      expect(
        await runProgram(`
(import image)
(beside/align "top" (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
`),
      ).toEqual([
        '(beside "top" 14 10 (vector (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255))))',
      ])
    })

    test('rejects a non-string alignment', async () => {
      expect(
        await runProgram(`
(import image)
(beside/align 5 (rectangle 10 10 "solid" "red"))
`),
      ).toEqual([
        'Runtime error: (beside/align) expected a string as the first argument, received number',
      ])
    })
  })

  describe('above', () => {
    test('takes the max width and sums heights, aligned to middle', async () => {
      expect(
        await runProgram(`
(import image)
(above (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
`),
      ).toEqual([
        '(above "middle" 10 16 (vector (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255))))',
      ])
    })

    test('with no drawings, both dimensions are 0', async () => {
      expect(
        await runProgram(`
(import image)
(above)
`),
      ).toEqual(['(above "middle" 0 0 (vector))'])
    })
  })

  describe('above/align', () => {
    test('records the given alignment', async () => {
      expect(
        await runProgram(`
(import image)
(above/align "left" (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
`),
      ).toEqual([
        '(above "left" 10 16 (vector (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255))))',
      ])
    })

    test('rejects a non-string alignment', async () => {
      expect(
        await runProgram(`
(import image)
(above/align 5 (rectangle 10 10 "solid" "red"))
`),
      ).toEqual([
        'Runtime error: (above/align) expected a string as the first argument, received number',
      ])
    })
  })

  describe('overlay', () => {
    test('takes the max width and max height, aligned to middle/center', async () => {
      expect(
        await runProgram(`
(import image)
(overlay (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
`),
      ).toEqual([
        '(overlay "middle" "center" 10 10 (vector (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255))))',
      ])
    })

    test('with no drawings, both dimensions are 0', async () => {
      expect(
        await runProgram(`
(import image)
(overlay)
`),
      ).toEqual(['(overlay "middle" "center" 0 0 (vector))'])
    })
  })

  describe('overlay/align', () => {
    test('records the given x- and y-alignments', async () => {
      expect(
        await runProgram(`
(import image)
(overlay/align "left" "top" (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
`),
      ).toEqual([
        '(overlay "left" "top" 10 10 (vector (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255))))',
      ])
    })

    test('rejects a non-string alignment', async () => {
      expect(
        await runProgram(`
(import image)
(overlay/align "left" 5 (rectangle 10 10 "solid" "red"))
`),
      ).toEqual([
        'Runtime error: (overlay/align) expected a string as the second argument, received number',
      ])
    })
  })

  describe('overlay/offset', () => {
    test('grows the bounding box by the offset, in the direction of the offset', async () => {
      expect(
        await runProgram(`
(import image)
(overlay/offset 3 4 (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
(overlay/offset -3 -4 (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue"))
`),
      ).toEqual([
        '(overlayOffset 3 4 10 10 (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255)))',
        '(overlayOffset -3 -4 13 14 (rectangle 10 10 "solid" (rgb 255 0 0 255)) (ellipse 4 6 "solid" (rgb 0 0 255 255)))',
      ])
    })

    test('a zero offset just stacks the two drawings', async () => {
      expect(
        await runProgram(`
(import image)
(overlay/offset 0 0 (rectangle 10 10 "solid" "red") (rectangle 10 10 "solid" "blue"))
`),
      ).toEqual([
        '(overlayOffset 0 0 10 10 (rectangle 10 10 "solid" (rgb 255 0 0 255)) (rectangle 10 10 "solid" (rgb 0 0 255 255)))',
      ])
    })

    test('rejects a non-image d1 or d2', async () => {
      expect(
        await runProgram(`
(import image)
(overlay/offset 0 0 "not-a-drawing" (rectangle 10 10 "solid" "red"))
`),
      ).toEqual([
        'Runtime error: (overlay/offset) expected a drawing as the third argument, received string',
      ])
    })
  })

  describe('rotate', () => {
    test('grows the bounding box to fit the rotated drawing', async () => {
      expect(
        await runProgram(`
(import image)
(rotate 45 (rectangle 10 10 "solid" "red"))
`),
      ).toEqual([
        '(rotate 14.142135624 14.142135624 7.071067812 0 45 (rectangle 10 10 "solid" (rgb 255 0 0 255)))',
      ])
    })

    test('a 0-degree rotation leaves the bounding box unchanged', async () => {
      expect(
        await runProgram(`
(import image)
(rotate 0 (rectangle 10 10 "solid" "red"))
`),
      ).toEqual(['(rotate 10 10 0 0 0 (rectangle 10 10 "solid" (rgb 255 0 0 255)))'])
    })

    test('rejects a non-numeric angle or a non-image drawing', async () => {
      expect(
        await runProgram(`
(import image)
(rotate "a" (rectangle 10 10 "solid" "red"))
(rotate 45 5)
`),
      ).toEqual([
        'Runtime error: (rotate) expected a number as the first argument, received string',
        'Runtime error: (rotate) expected a drawing as the second argument, received number',
      ])
    })
  })

  describe('with-dash', () => {
    test('records the dash spec and inherits the size of the wrapped drawing', async () => {
      expect(
        await runProgram(`
(import image)
(with-dash (list 4 2) (rectangle 10 10 "solid" "red"))
`),
      ).toEqual([
        '(withDash (vector 4 2) (rectangle 10 10 "solid" (rgb 255 0 0 255)) 10 10)',
      ])
    })

    test('an empty dash spec is stored as an empty vector', async () => {
      expect(
        await runProgram(`
(import image)
(with-dash (list) (rectangle 10 10 "solid" "red"))
`),
      ).toEqual([
        '(withDash (vector) (rectangle 10 10 "solid" (rgb 255 0 0 255)) 10 10)',
      ])
    })

    test('rejects a non-list dash spec or a non-image drawing', async () => {
      expect(
        await runProgram(`
(import image)
(with-dash 5 (rectangle 10 10 "solid" "red"))
(with-dash (list 4 2) 5)
`),
      ).toEqual([
        'Runtime error: (with-dash) expected a list as the first argument, received number',
        'Runtime error: (with-dash) expected a drawing as the second argument, received number',
      ])
    })
  })

  describe('text', () => {
    // vitest-canvas-mock's measureText reports width = text length and zero
    // ascent/descent, so "hi" is a deterministic 2x1 box under jsdom.
    test('constructs a text drawing, defaulting the font to Arial', async () => {
      expect(
        await runProgram(`
(import image)
(text "hi" 12 "black")
`),
      ).toEqual(['(text 2 1 "hi" 12 (rgb 0 0 0 255) (font "Arial" "sans-serif" #f #f))'])
    })

    test('accepts a font as an optional fourth argument', async () => {
      expect(
        await runProgram(`
(import image)
(text "hi" 12 "black" (font "Georgia" "serif" #t #f))
`),
      ).toEqual(['(text 2 1 "hi" 12 (rgb 0 0 0 255) (font "Georgia" "serif" #t #f))'])
    })
  })

  describe('solid-square and outlined-square', () => {
    test('are equivalent to square with a fixed fill', async () => {
      expect(
        await runProgram(`
(import image)
(solid-square 10 "red")
(outlined-square 10 "red")
`),
      ).toEqual([
        '(rectangle 10 10 "solid" (rgb 255 0 0 255))',
        '(rectangle 11 11 "outline" (rgb 255 0 0 255) 1)',
      ])
    })

    test('reject a non-color', async () => {
      expect(
        await runProgram(`
(import image)
(solid-square 10 5)
(outlined-square 10 5)
`),
      ).toEqual([
        'Runtime error: (solid-square) expected a color as the second argument, received number',
        'Runtime error: (outlined-square) expected a color as the second argument, received number',
      ])
    })
  })

  describe('solid-rectangle and outlined-rectangle', () => {
    test('are equivalent to rectangle with a fixed fill', async () => {
      expect(
        await runProgram(`
(import image)
(solid-rectangle 10 20 "red")
(outlined-rectangle 10 20 "red")
`),
      ).toEqual([
        '(rectangle 10 20 "solid" (rgb 255 0 0 255))',
        '(rectangle 11 21 "outline" (rgb 255 0 0 255) 1)',
      ])
    })

    test('reject a non-numeric width or height', async () => {
      expect(
        await runProgram(`
(import image)
(solid-rectangle "a" 20 "red")
(outlined-rectangle 10 "a" "red")
`),
      ).toEqual([
        'Runtime error: (solid-rectangle) expected a number as the first argument, received string',
        'Runtime error: (outlined-rectangle) expected a number as the second argument, received string',
      ])
    })
  })

  describe('solid-circle and outlined-circle', () => {
    test('are equivalent to circle with a fixed fill', async () => {
      expect(
        await runProgram(`
(import image)
(solid-circle 10 "red")
(outlined-circle 10 "red" 1)
`),
      ).toEqual([
        '(ellipse 10 10 "solid" (rgb 255 0 0 255))',
        '(ellipse 11 11 "outline" (rgb 255 0 0 255) 1)',
      ])
    })

    test('reject a non-color', async () => {
      expect(
        await runProgram(`
(import image)
(solid-circle 10 5)
`),
      ).toEqual([
        'Runtime error: (solid-circle) expected a color as the second argument, received number',
      ])
    })
  })

  describe('solid-ellipse and outlined-ellipse', () => {
    test('are equivalent to ellipse with a fixed fill', async () => {
      expect(
        await runProgram(`
(import image)
(solid-ellipse 10 20 "red")
(outlined-ellipse 10 20 "red")
`),
      ).toEqual([
        '(ellipse 10 20 "solid" (rgb 255 0 0 255))',
        '(ellipse 11 21 "outline" (rgb 255 0 0 255) 1)',
      ])
    })

    test('reject a non-numeric width or height', async () => {
      expect(
        await runProgram(`
(import image)
(solid-ellipse "a" 20 "red")
`),
      ).toEqual([
        'Runtime error: (solid-ellipse) expected an integer as the first argument, received string',
      ])
    })
  })

  describe('solid-triangle and outlined-triangle', () => {
    test('are equivalent to triangle with a fixed fill', async () => {
      expect(
        await runProgram(`
(import image)
(solid-triangle 10 "red")
(outlined-triangle 10 "red")
`),
      ).toEqual([
        '(triangle 10 8.660254037844386 "solid" (rgb 255 0 0 255))',
        '(triangle 11 9.660254037844386 "outline" (rgb 255 0 0 255) 1)',
      ])
    })

    test('reject a non-numeric length', async () => {
      expect(
        await runProgram(`
(import image)
(solid-triangle "a" "red")
`),
      ).toEqual([
        'Runtime error: (solid-triangle) expected a number as the first argument, received string',
      ])
    })
  })

  describe('solid-isosceles-triangle and outlined-isosceles-triangle', () => {
    test('are equivalent to isosceles-triangle with a fixed fill', async () => {
      expect(
        await runProgram(`
(import image)
(solid-isosceles-triangle 10 20 "red")
(outlined-isosceles-triangle 10 20 "red")
`),
      ).toEqual([
        '(triangle 10 20 "solid" (rgb 255 0 0 255))',
        '(triangle 11 21 "outline" (rgb 255 0 0 255) 1)',
      ])
    })

    test('reject a non-numeric width or height', async () => {
      expect(
        await runProgram(`
(import image)
(solid-isosceles-triangle 10 "a" "red")
`),
      ).toEqual([
        'Runtime error: (solid-isosceles-triangle) expected a number as the second argument, received string',
      ])
    })
  })

  describe('image-width', () => {
    test('reads the width field of a drawing', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-width (rectangle 10 20 "solid" "red"))
(drawing-width (beside (rectangle 10 10 "solid" "red") (rectangle 5 5 "solid" "blue")))
`),
      ).toEqual(['10', '15'])
    })

    test('rejects a non-image value, including a canvas', async () => {
      expect(
        await runProgram(`
(import image)
(import canvas)
(drawing-width 5)
(drawing-width (make-canvas 20 15))
`),
      ).toEqual([
        'Runtime error: (drawing-width) expected a drawing as the first argument, received number',
        'Runtime error: (drawing-width) expected a drawing as the first argument, received object',
      ])
    })
  })

  describe('image-height', () => {
    test('reads the height field of a drawing', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-height (rectangle 10 20 "solid" "red"))
(drawing-height (above (rectangle 10 10 "solid" "red") (rectangle 5 5 "solid" "blue")))
`),
      ).toEqual(['20', '15'])
    })

    test('rejects a non-image value, including a canvas', async () => {
      expect(
        await runProgram(`
(import image)
(import canvas)
(drawing-height 5)
(drawing-height (make-canvas 20 15))
`),
      ).toEqual([
        'Runtime error: (drawing-height) expected a drawing as the first argument, received number',
        'Runtime error: (drawing-height) expected a drawing as the first argument, received object',
      ])
    })
  })

  describe('image-color', () => {
    test('reads the color of a leaf drawing', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-color (rectangle 10 20 "solid" "red"))
`),
      ).toEqual(['(rgb 255 0 0 255)'])
    })

    test('averages the colors of the children of a composite drawing', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-color (beside (rectangle 10 10 "solid" "red") (rectangle 5 5 "solid" "blue")))
(drawing-color (overlay/offset 3 4 (rectangle 10 10 "solid" "red") (rectangle 5 5 "solid" "blue")))
`),
      ).toEqual(['(rgb 128 0 128 255)', '(rgb 128 0 128 255)'])
    })

    test('passes through the wrapped color for rotate and with-dash', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-color (rotate 45 (rectangle 10 10 "solid" "red")))
(drawing-color (with-dash (list 4 2) (rectangle 10 10 "solid" "red")))
`),
      ).toEqual(['(rgb 255 0 0 255)', '(rgb 255 0 0 255)'])
    })

    test('reads the color of a text leaf', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-color (text "hi" 12 "black"))
`),
      ).toEqual(['(rgb 0 0 0 255)'])
    })

    test('rejects a non-image value', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-color 5)
`),
      ).toEqual([
        'Runtime error: (drawing-color) expected a drawing as the first argument, received number',
      ])
    })
  })

  describe('image-recolor', () => {
    test('replaces the color of a leaf drawing, accepting a string or rgb color', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-recolor (rectangle 10 10 "solid" "red") "blue")
(drawing-recolor (rectangle 10 10 "solid" "red") (rgb 1 2 3))
`),
      ).toEqual([
        '(rectangle 10 10 "solid" (rgb 0 0 255 255))',
        '(rectangle 10 10 "solid" (rgb 1 2 3 255))',
      ])
    })

    test('recursively recolors every leaf of a composite drawing, preserving structure', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-recolor (beside (rectangle 10 10 "solid" "red") (ellipse 4 6 "solid" "blue")) "green")
(drawing-recolor (rotate 45 (rectangle 10 10 "solid" "red")) "green")
(drawing-recolor (with-dash (list 4 2) (rectangle 10 10 "solid" "red")) "green")
`),
      ).toEqual([
        '(beside "center" 14 10 (vector (rectangle 10 10 "solid" (rgb 0 128 0 255)) (ellipse 4 6 "solid" (rgb 0 128 0 255))))',
        '(rotate 14.142135624 14.142135624 7.071067812 0 45 (rectangle 10 10 "solid" (rgb 0 128 0 255)))',
        '(withDash (vector 4 2) (rectangle 10 10 "solid" (rgb 0 128 0 255)) 10 10)',
      ])
    })

    // The text branch rebuilds the drawing with drawing.color, not the
    // requested color, so a text leaf comes back with its original color.
    test('leaves a text leaf with its original color', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-recolor (text "hi" 12 "black") "green")
`),
      ).toEqual(['(text 2 1 "hi" 12 (rgb 0 0 0 255) (font "Arial" "sans-serif" #f #f))'])
    })

    test('rejects a non-image value or a non-color', async () => {
      expect(
        await runProgram(`
(import image)
(drawing-recolor 5 "red")
(drawing-recolor (rectangle 10 10 "solid" "red") 5)
`),
      ).toEqual([
        'Runtime error: (drawing-recolor) expected a drawing as the first argument, received number',
        'Runtime error: (drawing-recolor) expected a color as the second argument, received number',
      ])
    })
  })
})

describe('image transforms', () => {
  describe('with-image-file', () => {
    test('wraps the callback in a reactive-image-file struct', async () => {
      expect(
        await runProgram(`
(import image)
(with-image-file (lambda (x) x))
(with-image-file car)
`),
      ).toEqual([
        '(reactive-image-file [Function: ##anonymous##])',
        '(reactive-image-file [Function: car])',
      ])
    })

    // with-image-file is a pure struct constructor -- it never calls the
    // callback (the loading/invocation logic lives in the file-chooser
    // renderer), so a callback that would error if run must still produce
    // just the struct here, not a runtime error.
    test('never invokes the callback', async () => {
      expect(
        await runProgram(`
(import image)
(with-image-file (lambda (x) (error "should never run")))
`),
      ).toEqual(['(reactive-image-file [Function: ##anonymous##])'])
    })

    test('rejects a non-procedure callback', async () => {
      expect(
        await runProgram(`
(import image)
(with-image-file 5)
`),
      ).toEqual([
        'Runtime error: (with-image-file) expected a procedure as the first argument, received number',
      ])
    })

    test('requires exactly one argument', async () => {
      expect(
        await runProgram(`
(import image)
(with-image-file)
(with-image-file car car)
`),
      ).toEqual([
        'Runtime error: (with-image-file) Arity mismatch in function call: expected 1 argument, got 0',
        'Runtime error: (with-image-file) Arity mismatch in function call: expected 1 argument, got 2',
      ])
    })
  })

  // reactive-image-file? has no Scheme-level binding in image.scm (the predicate
  // is only wired up as an html/vue custom-render check), so it is exercised by
  // importing the JS predicate directly rather than through runProgram.
  describe('reactive-image-file?', () => {
    const dummyScamperFn = ((..._args: L.Value[]) => undefined) as L.ScamperFn

    test('is true for a value made by with-image-file', () => {
      expect(image_isReactiveImageFile(image_withImageFile(dummyScamperFn))).toBe(true)
    })

    test('is false for non-reactive-image-file values', () => {
      expect(image_isReactiveImageFile(5)).toBe(false)
      expect(image_isReactiveImageFile('reactive-image-file')).toBe(false)
    })
  })
})

// Rotating a drawing measures a new axis-aligned box around it. Asserting the
// box is a positive size exercises every drawing kind without depending on the
// exact irrational post-rotation dimensions; those are checked in
// test/regressions/rotate-whitespace.test.ts.
describe('rotate produces a positive box for every shape', () => {
  async function rotatedIsPositive(shape: string): Promise<string[]> {
    return runProgram(`
(import image)
(> (drawing-width (rotate 45 ${shape})) 0)
(> (drawing-height (rotate 45 ${shape})) 0)
`)
  }

  test('ellipse', async () => {
    expect(await rotatedIsPositive('(ellipse 10 20 "solid" "red")')).toEqual(['#t', '#t'])
  })
  test('rectangle', async () => {
    expect(await rotatedIsPositive('(rectangle 10 20 "solid" "red")')).toEqual(['#t', '#t'])
  })
  test('triangle', async () => {
    expect(await rotatedIsPositive('(triangle 10 "solid" "red")')).toEqual(['#t', '#t'])
  })
  test('path', async () => {
    expect(await rotatedIsPositive('(path 10 10 (list (pair 0 0) (pair 5 5) (pair 10 0)) "solid" "red")')).toEqual(['#t', '#t'])
  })
  test('beside', async () => {
    expect(await rotatedIsPositive('(beside (square 5 "solid" "red") (square 8 "solid" "blue"))')).toEqual(['#t', '#t'])
  })
  // Regression for #253: rotating an `above` used to throw a ReferenceError.
  test('above', async () => {
    expect(await rotatedIsPositive('(above (square 5 "solid" "red") (square 8 "solid" "blue"))')).toEqual(['#t', '#t'])
  })
  test('overlay', async () => {
    expect(await rotatedIsPositive('(overlay (square 5 "solid" "red") (square 8 "solid" "blue"))')).toEqual(['#t', '#t'])
  })
  test('overlay/offset', async () => {
    expect(await rotatedIsPositive('(overlay/offset 3 4 (square 5 "solid" "red") (square 8 "solid" "blue"))')).toEqual(['#t', '#t'])
  })
  test('nested rotate', async () => {
    expect(await rotatedIsPositive('(rotate 30 (rectangle 10 10 "solid" "red"))')).toEqual(['#t', '#t'])
  })
  test('with-dash', async () => {
    expect(await rotatedIsPositive('(with-dash (list 5 5) (rectangle 10 20 "solid" "red"))')).toEqual(['#t', '#t'])
  })
  test('text', async () => {
    expect(await rotatedIsPositive('(text "hi" 20 "black")')).toEqual(['#t', '#t'])
  })
})

// The block above only proves each shape rotates. These verify the box is
// actually correct: rotating an asymmetric shape 90 degrees should swap its
// declared width and height, which a swapped-axis regression would break.
// (rounded to absorb the cos(90) float dust; the exact-value path is covered
// by the `rotate` constructor test above.)
describe('rotation dimensions (declared-corner correctness)', () => {
  async function rounded90Dims(shape: string): Promise<string[]> {
    return runProgram(`
(import image)
(round (drawing-width (rotate 90 ${shape})))
(round (drawing-height (rotate 90 ${shape})))
`)
  }

  test('ellipse swaps 10x20 -> 20x10', async () => {
    expect(await rounded90Dims('(ellipse 10 20 "solid" "red")')).toEqual(['20', '10'])
  })
  test('rectangle swaps 10x20 -> 20x10', async () => {
    expect(await rounded90Dims('(rectangle 10 20 "solid" "red")')).toEqual(['20', '10'])
  })
  test('isosceles-triangle swaps 10x20 -> 20x10', async () => {
    expect(await rounded90Dims('(isosceles-triangle 10 20 "solid" "red")')).toEqual(['20', '10'])
  })
  test('path swaps its 30x10 bounds -> 10x30', async () => {
    expect(await rounded90Dims('(path 30 10 (list (pair 0 0) (pair 30 0) (pair 15 10)) "solid" "red")')).toEqual(['10', '30'])
  })
  test('beside recurses into children (20x4 -> 4x20)', async () => {
    expect(await rounded90Dims('(beside (rectangle 10 4 "solid" "red") (rectangle 10 4 "solid" "blue"))')).toEqual(['4', '20'])
  })
  // #253: the `above` case must stack heights via `yOffset` -- two 4x10 boxes
  // are 4x20 unrotated, so a 90-degree turn yields 20x4.
  test('above stacks children heights (4x20 -> 20x4)', async () => {
    expect(await rounded90Dims('(above (rectangle 4 10 "solid" "red") (rectangle 4 10 "solid" "blue"))')).toEqual(['20', '4'])
  })
})

describe('image-color of composite drawings', () => {
  test('beside/above/overlay average their children (uniform colour)', async () => {
    expect(await runProgram(`
(import image)
(drawing-color (beside (square 10 "solid" "red") (square 10 "solid" "red")))
(drawing-color (above (square 10 "solid" "red") (square 10 "solid" "red")))
(drawing-color (overlay (square 10 "solid" "red") (square 10 "solid" "red")))
`)).toEqual([
      '(rgb 255 0 0 255)',
      '(rgb 255 0 0 255)',
      '(rgb 255 0 0 255)',
    ])
  })
  test('overlay/offset averages its two drawings', async () => {
    expect(await runProgram(`
(import image)
(drawing-color (overlay/offset 2 2 (square 10 "solid" "red") (square 10 "solid" "red")))
`)).toEqual(['(rgb 255 0 0 255)'])
  })
  test('rotate and with-dash delegate to the wrapped drawing', async () => {
    expect(await runProgram(`
(import image)
(drawing-color (rotate 45 (square 10 "solid" "red")))
(drawing-color (with-dash (list 5 5) (square 10 "solid" "red")))
`)).toEqual(['(rgb 255 0 0 255)', '(rgb 255 0 0 255)'])
  })
  test('text returns its own colour', async () => {
    expect(await runProgram(`
(import image)
(drawing-color (text "hi" 20 "red"))
`)).toEqual(['(rgb 255 0 0 255)'])
  })
})

describe('image-recolor of composite drawings', () => {
  // image-recolor rebuilds each drawing kind with the new colour; checking the
  // recoloured drawing's colour confirms the rebuild reached every leaf.
  test('leaf kinds (triangle, path)', async () => {
    expect(await runProgram(`
(import image)
(drawing-color (drawing-recolor (triangle 10 "solid" "red") "green"))
(drawing-color (drawing-recolor (path 10 10 (list (pair 0 0) (pair 5 5)) "solid" "red") "green"))
`)).toEqual(['(rgb 0 128 0 255)', '(rgb 0 128 0 255)'])
  })
  test('aggregate kinds (above, overlay, overlay/offset)', async () => {
    expect(await runProgram(`
(import image)
(drawing-color (drawing-recolor (above (square 5 "solid" "red") (square 8 "solid" "red")) "green"))
(drawing-color (drawing-recolor (overlay (square 5 "solid" "red") (square 8 "solid" "red")) "green"))
(drawing-color (drawing-recolor (overlay/offset 2 2 (square 5 "solid" "red") (square 8 "solid" "red")) "green"))
`)).toEqual(['(rgb 0 128 0 255)', '(rgb 0 128 0 255)', '(rgb 0 128 0 255)'])
  })
  test('wrapper kinds (rotate, with-dash)', async () => {
    expect(await runProgram(`
(import image)
(drawing-color (drawing-recolor (rotate 45 (square 5 "solid" "red")) "green"))
(drawing-color (drawing-recolor (with-dash (list 5 5) (square 5 "solid" "red")) "green"))
`)).toEqual(['(rgb 0 128 0 255)', '(rgb 0 128 0 255)'])
  })
})

describe('overlay/offset dimension branches', () => {
  // The width/height are computed by cases on whether d1 is larger than d2 and
  // whether the offset is positive; cover the smaller-d1, positive-offset case
  // (distinct from the larger-d1 cases the constructor tests already hit).
  test('smaller first drawing with positive offset stays positive', async () => {
    expect(await runProgram(`
(import image)
(> (drawing-width (overlay/offset 3 4 (square 5 "solid" "red") (square 20 "solid" "blue"))) 0)
(> (drawing-height (overlay/offset 3 4 (square 5 "solid" "red") (square 20 "solid" "blue"))) 0)
`)).toEqual(['#t', '#t'])
  })
})

describe('image-width / image-height of a canvas', () => {
  // A canvas is not a drawing struct, so image-width/height fall through to the
  // HTMLCanvasElement branch. The Scamper-level contract rejects a raw canvas,
  // so exercise that fallback by calling the JS functions directly.
  test('return the canvas dimensions', () => {
    const canvas = document.createElement('canvas')
    canvas.width = 30
    canvas.height = 20
    expect(drawing_drawingWidth(canvas as unknown as never)).toBe(30)
    expect(drawing_drawingHeight(canvas as unknown as never)).toBe(20)
  })
})

describe('colour edge cases', () => {
  // Too few args trip the outer call-arity contract; too many (5) reach
  // color_hsv's own "expected 3 or 4 arguments" guard.
  test('hsv rejects too many arguments', async () => {
    expect(await runProgram(`
(import image)
(hsv 1 2 3 4 5)
`)).toEqual(['Runtime error: (hsv) expected 3 or 4 arguments, received 5'])
  })
  test('rgb-hue of a grey colour is a hue in [0, 360)', async () => {
    expect(await runProgram(`
(import image)
(and (>= (rgb-hue (rgb 5 5 5)) 0) (< (rgb-hue (rgb 5 5 5)) 360))
`)).toEqual(['#t'])
  })
})

// N.B., pixel-map is a Scheme function (image.scm) composing drawing->pixels,
// vector-map, and pixels->image. jsdom's canvas mock doesn't round-trip pixel
// data (getImageData returns zeros), so the per-pixel color transform is covered
// by the real-canvas browser tests; here we verify the composition runs
// end-to-end, returns a canvas, and preserves the pixel grid.
describe('pixel-map', () => {
  test('maps over a canvas, returning a same-size canvas of rgb pixels', async () => {
    expect(await runProgram(`
(import image)
(define c (drawing->canvas (solid-square 2 "blue")))
(canvas-width c)
(canvas-height c)
(canvas? (pixel-map (lambda (p) p) c))
(vector-length (canvas->pixels (pixel-map (lambda (p) p) c)))
(rgb? (vector-ref (canvas->pixels (pixel-map (lambda (p) (rgb-greyscale p)) c)) 0))
`)).toEqual(['2', '2', '#t', '4', '#t'])
  })
})

// image-load / image-save! (issue #452) suspend the fiber on an async
// filesystem action, the same shape as the `file` library's primitives, so they
// are run through runProgram against an in-memory MockFileSystem exactly as
// test/libs/file.test.ts does.
//
// Only the paths that fail *before* any decoding live here: jsdom loads no
// resources, so an <img> given a blob URL fires neither onload nor onerror and
// a test that reached one would simply hang. The round trip through a real
// image codec is in image.browser.test.ts.
describe('image-load, image-save!', () => {
  beforeEach(async () => {
    setBackend(localBackend(await MockFileSystem.create()))
  })

  test('a missing file raises a runtime error', async () => {
    expect(await runProgram('(import image)\n(image-load "nope.png")')).toEqual([
      'Runtime error: File "nope.png" does not exist',
    ])
  })

  test('a name that is not an image says so rather than failing to decode', async () => {
    expect(await runProgram('(import image)\n(image-load "notes.txt")')).toEqual([
      'Runtime error: Cannot load "notes.txt" as an image: its name must end in one of .png, .jpg, .jpeg, .gif, .webp, .bmp, .ico, .avif, .svg',
    ])
  })

  test('a failed load is catchable by with-handler', async () => {
    expect(await runProgram(`
(import image)
(with-handler (lambda (e) "caught") (lambda () (image-load "nope.png")))
`)).toEqual(['"caught"'])
  })

  test('image-save! refuses a format a canvas cannot be encoded into', async () => {
    expect(await runProgram(`
(import image)
(image-save! (drawing->canvas (solid-square 2 "blue")) "out.gif")
`)).toEqual([
      'Runtime error: Cannot save "out.gif": an image can be saved as .png, .jpg, .jpeg, .webp',
    ])
  })

  test('image-save! requires a canvas', async () => {
    expect(await runProgram(`
(import image)
(image-save! "not-a-canvas" "out.png")
`)).toEqual(['Runtime error: (image-save!) expected a canvas as the first argument, received string'])
  })
})

// The shapes ported from the csc151 library (#432), together with the
// predicates and accessors that ask a shape what it is. Those predicates are
// structural -- a 20x20 ellipse *is* a circle -- which is what csc151 does and
// what lets `circle` stay an Ellipse and `square` a Rectangle here.
describe('csc151 shapes', () => {
  describe('polygon', () => {
    test('is sized to fit its own points, wherever they start', async () => {
      expect(await runProgram(`
(import image)
(define tri (list (pair 0 0) (pair 20 0) (pair 10 30)))
(image-width (solid-polygon tri "red"))
(image-height (solid-polygon tri "red"))
(image-width (solid-polygon (list (pair 100 50) (pair 120 50) (pair 110 80)) "red"))
`)).toEqual(['20', '30', '20'])
    })

    test('an outline grows the box by its line width', async () => {
      expect(await runProgram(`
(import image)
(image-width (outlined-polygon (list (pair 0 0) (pair 20 0) (pair 10 30)) "red" 4))
(image-height (outlined-polygon (list (pair 0 0) (pair 20 0) (pair 10 30)) "red" 4))
`)).toEqual(['24', '34'])
    })

    test('polygon-points reports the vertices, translated to the origin', async () => {
      expect(await runProgram(`
(import image)
(polygon-points (solid-polygon (list (pair 100 50) (pair 120 50) (pair 110 80)) "red"))
`)).toEqual(['(list (pair 0 0) (pair 20 0) (pair 10 30))'])
    })

    test('an empty polygon has no size rather than a negative one', async () => {
      expect(await runProgram(`
(import image)
(image-width (solid-polygon null "red"))
(image-height (solid-polygon null "red"))
`)).toEqual(['0', '0'])
    })
  })

  describe('diamond', () => {
    test('takes the size it is given', async () => {
      expect(await runProgram(`
(import image)
(image-width (solid-diamond 20 30 "red"))
(image-height (solid-diamond 20 30 "red"))
(image-width (outlined-diamond 20 30 "red" 4))
(diamond-width (outlined-diamond 20 30 "red" 4))
(diamond-height (solid-diamond 20 30 "red"))
`)).toEqual(['20', '30', '24', '20', '30'])
    })

    test('its vertices are the midpoints of its box', async () => {
      expect(await runProgram(`
(import image)
(polygon-points (solid-diamond 20 30 "red"))
`)).toEqual(['(list (pair 10 0) (pair 20 15) (pair 10 30) (pair 0 15))'])
    })
  })

  describe('right-triangle', () => {
    test('takes the size it is given, right angle at the bottom-left', async () => {
      expect(await runProgram(`
(import image)
(image-width (solid-right-triangle 20 30 "blue"))
(image-height (solid-right-triangle 20 30 "blue"))
(right-triangle-width (solid-right-triangle 20 30 "blue"))
(right-triangle-height (solid-right-triangle 20 30 "blue"))
(polygon-points (solid-right-triangle 20 30 "blue"))
`)).toEqual(['20', '30', '20', '30',
        '(list (pair 0 0) (pair 20 30) (pair 0 30))'])
    })
  })

  describe('equilateral-triangle', () => {
    // It is `triangle` under another name -- Scamper's triangle already derives
    // the height that makes all three edges equal.
    test('is the same shape as triangle', async () => {
      expect(await runProgram(`
(import image)
(equal? (image-width (solid-equilateral-triangle 20 "red"))
        (image-width (solid-triangle 20 "red")))
(equal? (image-height (solid-equilateral-triangle 20 "red"))
        (image-height (solid-triangle 20 "red")))
(equilateral-triangle-edge (solid-equilateral-triangle 20 "red"))
`)).toEqual(['#t', '#t', '20'])
    })
  })

  describe('wedge', () => {
    test('a quarter turn occupies one quadrant of its circle', async () => {
      expect(await runProgram(`
(import image)
(image-width (solid-wedge 10 90 "green"))
(image-height (solid-wedge 10 90 "green"))
`)).toEqual(['10', '10'])
    })

    test('a full turn is as big as the whole circle', async () => {
      expect(await runProgram(`
(import image)
(image-width (solid-wedge 10 360 "green"))
(image-height (solid-wedge 10 360 "green"))
`)).toEqual(['20', '20'])
    })

    test('a half turn is a semicircle', async () => {
      expect(await runProgram(`
(import image)
(image-width (solid-wedge 10 180 "green"))
(image-height (solid-wedge 10 180 "green"))
`)).toEqual(['20', '10'])
    })

    test('reports the radius and angle it was given', async () => {
      expect(await runProgram(`
(import image)
(wedge-radius (solid-wedge 10 90 "green"))
(wedge-angle (solid-wedge 10 90 "green"))
(image-width (outlined-wedge 10 90 "green" 4))
`)).toEqual(['10', '90', '14'])
    })
  })

  describe('predicates', () => {
    test('ask what a shape is, not how it was built', async () => {
      expect(await runProgram(`
(import image)
(circle? (solid-ellipse 20 20 "red"))
(circle? (solid-ellipse 20 30 "red"))
(square? (solid-rectangle 20 20 "red"))
(square? (solid-rectangle 20 30 "red"))
(equilateral-triangle? (solid-triangle 20 "red"))
(equilateral-triangle? (solid-isosceles-triangle 20 20 "red"))
`)).toEqual(['#t', '#f', '#t', '#f', '#t', '#f'])
    })

    test('an outline does not change what a shape is', async () => {
      expect(await runProgram(`
(import image)
(circle? (outlined-circle 20 "red" 4))
(square? (outlined-square 20 "red" 4))
(equilateral-triangle? (outlined-triangle 20 "red" 4))
`)).toEqual(['#t', '#t', '#t'])
    })

    test('the new shapes recognise themselves', async () => {
      expect(await runProgram(`
(import image)
(diamond? (solid-diamond 20 30 "red"))
(right-triangle? (solid-right-triangle 20 30 "red"))
(wedge? (solid-wedge 10 90 "red"))
(polygon? (solid-polygon (list (pair 0 0) (pair 10 0) (pair 5 8)) "red"))
`)).toEqual(['#t', '#t', '#t', '#t'])
    })

    test('a diamond and a right triangle are polygons, and not each other', async () => {
      expect(await runProgram(`
(import image)
(polygon? (solid-diamond 20 30 "red"))
(polygon? (solid-right-triangle 20 30 "red"))
(diamond? (solid-right-triangle 20 30 "red"))
(right-triangle? (solid-diamond 20 30 "red"))
(diamond? (solid-circle 20 "red"))
(wedge? (solid-circle 20 "red"))
`)).toEqual(['#t', '#t', '#f', '#f', '#f', '#f'])
    })

    test('solid? and outlined? split the shapes, and reject compositions', async () => {
      expect(await runProgram(`
(import image)
(solid? (solid-circle 20 "red"))
(outlined? (solid-circle 20 "red"))
(solid? (outlined-circle 20 "red" 2))
(outlined? (outlined-circle 20 "red" 2))
(solid? (beside (solid-circle 20 "red")))
(outlined? (beside (solid-circle 20 "red")))
(solid? 5)
`)).toEqual(['#t', '#f', '#f', '#t', '#f', '#f', '#f'])
    })
  })

  describe('accessors', () => {
    test('report the size the shape was given, not the box it occupies', async () => {
      expect(await runProgram(`
(import image)
(circle-diameter (outlined-circle 20 "red" 4))
(square-side (outlined-square 20 "red" 4))
(ellipse-width (outlined-ellipse 20 30 "red" 4))
(ellipse-height (outlined-ellipse 20 30 "red" 4))
(rectangle-width (outlined-rectangle 20 30 "red" 4))
(rectangle-height (outlined-rectangle 20 30 "red" 4))
(isosceles-triangle-width (outlined-isosceles-triangle 20 30 "red" 4))
(isosceles-triangle-height (outlined-isosceles-triangle 20 30 "red" 4))
`)).toEqual(['20', '20', '20', '30', '20', '30', '20', '30'])
    })

    // Nothing checks this by hand: the predicate in the docstring is what the
    // contract is derived from. See docs/library-development.md.
    test('reject a shape of the wrong kind', async () => {
      expect(await runProgram(`
(import image)
(wedge-radius (solid-circle 20 "red"))
(circle-diameter 5)
`)).toEqual([
        'Runtime error: (wedge-radius) expected a wedge as the first argument, received [Struct: ellipse]',
        'Runtime error: (circle-diameter) expected a circle as the first argument, received number',
      ])
    })
  })

  describe('image-* aliases', () => {
    test('are the drawing-* procedures under csc151 names', async () => {
      expect(await runProgram(`
(import image)
(equal? (image-width (solid-square 20 "red")) (drawing-width (solid-square 20 "red")))
(equal? (image-height (solid-square 20 "red")) (drawing-height (solid-square 20 "red")))
(equal? (image-color (solid-square 20 "red")) (drawing-color (solid-square 20 "red")))
(image-color (image-recolor (solid-square 20 "red") "blue"))
`)).toEqual(['#t', '#t', '#t', '(rgb 0 0 255 255)'])
    })
  })
})

describe('image descriptions', () => {
  test('a shape describes itself when it is not told what it is', async () => {
    expect(await runProgram(`
(import image)
(describe-image (solid-circle 20 "red"))
(describe-image (outlined-square 30 "blue" 2))
(describe-image (solid-ellipse 20 30 "red"))
(describe-image (solid-triangle 20 "red"))
(describe-image (solid-wedge 10 90 "green"))
(describe-image (solid-diamond 20 30 "purple"))
(describe-image (solid-right-triangle 20 30 "purple"))
(describe-image (solid-polygon (list (pair 0 0) (pair 10 0) (pair 5 8)) "orange"))
`)).toEqual([
      '"a solid red circle with diameter 20"',
      '"an outlined blue square with side 30"',
      '"a solid red ellipse with width 20 and height 30"',
      '"a solid red equilateral triangle with edge 20"',
      '"a solid green wedge with radius 10 and angle 90"',
      '"a solid purple diamond with width 20 and height 30"',
      '"a solid purple right triangle with width 20 and height 30"',
      '"a solid orange polygon with 3 vertices"',
    ])
  })

  test('a description given to a shape is returned verbatim', async () => {
    expect(await runProgram(`
(import image)
(describe-image (solid-circle 20 "red" "a sun"))
(image-description (outlined-square 30 "blue" 2 "a window"))
`)).toEqual(['"a sun"', '"a window"'])
  })

  test('image-description and describe-image are the same procedure', async () => {
    expect(await runProgram(`
(import image)
(equal? (image-description (solid-circle 20 "red"))
        (describe-image (solid-circle 20 "red")))
`)).toEqual(['#t'])
  })

  test('a composition describes itself from its parts', async () => {
    expect(await runProgram(`
(import image)
(describe-image (beside (solid-circle 20 "red") (outlined-square 30 "blue" 2)))
(describe-image (above (solid-circle 20 "red") (solid-circle 20 "red")))
`)).toEqual([
      '"a center-aligned sequence of images (a solid red circle with diameter 20' +
        ' beside an outlined blue square with side 30)"',
      '"a middle-aligned stack of images (a solid red circle with diameter 20' +
        ' above a solid red circle with diameter 20)"',
    ])
  })

  test("a part's own description is what the composition uses", async () => {
    expect(await runProgram(`
(import image)
(describe-image (beside (solid-circle 20 "red" "a sun") (solid-square 10 "green" "a leaf")))
`)).toEqual([
      '"a center-aligned sequence of images (a sun beside a leaf)"',
    ])
  })

  test('redescribe names a composition, which takes no description of its own', async () => {
    expect(await runProgram(`
(import image)
(describe-image (redescribe (beside (solid-circle 20 "red")) "two dots"))
(image-width (redescribe (solid-square 20 "red") "a box"))
`)).toEqual(['"two dots"', '20'])
  })

  test('a rotation and a recolouring keep the description they were given', async () => {
    expect(await runProgram(`
(import image)
(describe-image (rotate 45 (solid-square 20 "red" "a box")))
(describe-image (image-recolor (solid-square 20 "red" "a box") "blue"))
`)).toEqual([
      '"a box, rotated by 45 degrees"',
      '"a box"',
    ])
  })

  // A description is read aloud, and both renderers derive one on every
  // repaint, so a drawing built by recursion must not produce an unbounded one.
  test('a deeply nested composition is summarised rather than spelled out', async () => {
    expect(await runProgram(`
(import image)
(define nest
  (lambda (n)
    (if (= n 0)
        (solid-circle 5 "red")
        (beside (nest (- n 1)) (nest (- n 1))))))
(string-contains (describe-image (nest 6)) "a composition of 2 images")
(< (string-length (describe-image (nest 8))) 2000)
`)).toEqual(['#t', '#t'])
  })

  test('a wide composition lists a few parts and counts the rest', async () => {
    expect(await runProgram(`
(import image)
(describe-image (beside (solid-square 1 "red") (solid-square 2 "red")
                        (solid-square 3 "red") (solid-square 4 "red")
                        (solid-square 5 "red") (solid-square 6 "red")
                        (solid-square 7 "red") (solid-square 8 "red")))
`)).toEqual([
      '"a center-aligned sequence of images (a solid red square with side 1' +
        ' beside a solid red square with side 2' +
        ' beside a solid red square with side 3' +
        ' beside a solid red square with side 4' +
        ' beside a solid red square with side 5' +
        ' beside a solid red square with side 6, and 2 more)"',
    ])
  })

  test('a description wins over the derived wording, down to the cut-off', async () => {
    expect(await runProgram(`
(import image)
(define nest
  (lambda (n img)
    (if (= n 0) img (beside (nest (- n 1) img) (solid-square 1 "blue")))))
(string-contains (describe-image (nest 3 (solid-circle 5 "red" "a sun"))) "a sun")
(string-contains (describe-image (nest 6 (solid-circle 5 "red" "a sun"))) "a sun")
`)).toEqual(['#t', '#f'])
  })

  test('describe-color says how transparent and how exact a colour is', async () => {
    expect(await runProgram(`
(import image)
(describe-color "red")
(describe-color (rgb 250 2 2))
(describe-color (rgb 255 0 0 0))
(describe-color (rgb 255 0 0 100))
(rgb->color-name (rgb 255 0 0))
(color->color-name "Red")
`)).toEqual([
      '"red"',
      '"approximately red"',
      '"transparent"',
      '"semi-transparent red"',
      '"red"',
      '"red"',
    ])
  })
})
