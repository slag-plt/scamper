import * as L from '../../lpm'
import MessageRenderer from '../../lpm/renderers/message.js'
import TextRenderer from '../../lpm/renderers/text.js'

import colorsys from 'colorsys'

// NOTE: throughout the image library, we standardize on the `Rgb` struct as
//       the representation for colors. It is the responsibility of the various
//       data structures in the library to internally store colors as `Rgb`
//       values and accept multiple representations as input, converting via
//       `colorToRgb` as necessary.

/***** Generic Colors *********************************************************/

// N.B., `color` -- a legacy constructor from the htdp library -- was retired in
// #103. It was a pure alias for `rgb` whose documentation had never matched it:
// it listed its parameters as `r b g a` (the implementation took r, g, b, a),
// declared a `string?` return while returning an rgb, and capped alpha at 1.
// Rgb remains the stored color type for shapes; use `rgb` to build one.

/**
 * What a library function takes where it wants a colour: a CSS colour name, an
 * `rgb`, or an `hsv`. `color_colorToRgb` is what turns one into the `Rgb` that
 * shapes actually store.
 */
export type Color = string | Rgb | Hsv

/** Converts between various representations of color in Scamper. */
export function color_colorToRgb (v: L.Value): Rgb {
  if (color_isRgb(v)) {
    return v
  } else if (typeof v === 'string') {
    return color_colorNameToRgb(v)
  } else if (color_isHsv(v)) {
    return color_hsvToRgb(v)
  } else {
    throw new L.ScamperError('Runtime', `Shapes expect a valid color, received ${MessageRenderer.render(v)}`)
  }
}

export function color_colorQ (v: L.Value): boolean {
  return color_isColorName(v) ||
    color_isRgb(v) ||
    color_isHsv(v)
}

/***** RGB(A) Colors **********************************************************/

export interface Rgb extends L.Struct {
  [L.structKind]: 'rgb'
  red: number
  green: number
  blue: number
  alpha: number
}

export function color_isRgbComponent(v: L.Value): boolean {
  return L.isNumber(v) && v >= 0 && v <= 255
}

export function color_isRgbaComponent(v: L.Value): boolean {
  return Number.isInteger(v) && color_isRgbComponent(v)
}

// N.B., the name is not enough: a student may call a struct `rgb` as well.
export function color_isRgb (v: L.Value): v is Rgb {
  return L.isStructKind<Rgb>(v, 'rgb') &&
    L.isNumber(v.red) && L.isNumber(v.green) && L.isNumber(v.blue) && L.isNumber(v.alpha)
}

export function color_rgb(...args: number[]): Rgb {
  if (args.length !== 3 && args.length !== 4) {
    throw new L.ScamperError('Runtime', `expected 3 or 4 arguments, received ${args.length}`)
  }
  const red = Math.max(0, Math.min(args[0], 255))
  const green = Math.max(0, Math.min(args[1], 255))
  const blue = Math.max(0, Math.min(args[2], 255))
  const alpha = args[3] ?? 255
  return ({
    [L.scamperTag]: 'struct', [L.structKind]: 'rgb',
    red, green, blue, alpha
  })
}

export function color_rgbRed(rgba: Rgb): number {
  return rgba.red
}

export function color_rgbGreen(rgba: Rgb): number {
  return rgba.green
}

export function color_rgbBlue(rgba: Rgb): number {
  return rgba.blue
}

export function color_rgbAlpha(rgba: Rgb): number {
  return rgba.alpha
}

export function color_rgbDistance(rgba1: Rgb, rgba2: Rgb): number {
  return Math.sqrt(
    Math.pow(rgba1.red - rgba2.red, 2) +
    Math.pow(rgba1.green - rgba2.green, 2) +
    Math.pow(rgba1.blue - rgba2.blue, 2)
  )
}

/***** Color Names ************************************************************/

const namedCssColors = new Map<string, Rgb>([
  ['aliceblue', color_rgb(240, 248, 255)],
  ['antiquewhite', color_rgb(250, 235, 215)],
  ['aqua', color_rgb(0, 255, 255)],
  ['aquamarine', color_rgb(127, 255, 212)],
  ['azure', color_rgb(240, 255, 255)],
  ['beige', color_rgb(245, 245, 220)],
  ['bisque', color_rgb(255, 228, 196)],
  ['black', color_rgb(0, 0, 0)],
  ['blanchedalmond', color_rgb(255, 235, 205)],
  ['blue', color_rgb(0, 0, 255)],
  ['blueviolet', color_rgb(138, 43, 226)],
  ['brown', color_rgb(165, 42, 42)],
  ['burlywood', color_rgb(222, 184, 135)],
  ['cadetblue', color_rgb(95, 158, 160)],
  ['chartreuse', color_rgb(127, 255, 0)],
  ['chocolate', color_rgb(210, 105, 30)],
  ['coral', color_rgb(255, 127, 80)],
  ['cornflowerblue', color_rgb(100, 149, 237)],
  ['cornsilk', color_rgb(255, 248, 220)],
  ['crimson', color_rgb(220, 20, 60)],
  ['cyan', color_rgb(0, 255, 255)],
  ['darkblue', color_rgb(0, 0, 139)],
  ['darkcyan', color_rgb(0, 139, 139)],
  ['darkgoldenrod', color_rgb(184, 134, 11)],
  ['darkgray', color_rgb(169, 169, 169)],
  ['darkgreen', color_rgb(0, 100, 0)],
  ['darkkhaki', color_rgb(189, 183, 107)],
  ['darkmagenta', color_rgb(139, 0, 139)],
  ['darkolivegreen', color_rgb(85, 107, 47)],
  ['darkorange', color_rgb(255, 140, 0)],
  ['darkorchid', color_rgb(153, 50, 204)],
  ['darkred', color_rgb(139, 0, 0)],
  ['darksalmon', color_rgb(233, 150, 122)],
  ['darkseagreen', color_rgb(143, 188, 143)],
  ['darkslateblue', color_rgb(72, 61, 139)],
  ['darkslategray', color_rgb(47, 79, 79)],
  ['darkturquoise', color_rgb(0, 206, 209)],
  ['darkviolet', color_rgb(148, 0, 211)],
  ['deeppink', color_rgb(255, 20, 147)],
  ['deepskyblue', color_rgb(0, 191, 255)],
  ['dimgray', color_rgb(105, 105, 105)],
  ['dodgerblue', color_rgb(30, 144, 255)],
  ['firebrick', color_rgb(178, 34, 34)],
  ['floralwhite', color_rgb(255, 250, 240)],
  ['forestgreen', color_rgb(34, 139, 34)],
  ['fuchsia', color_rgb(255, 0, 255)],
  ['gainsboro', color_rgb(220, 220, 220)],
  ['ghostwhite', color_rgb(248, 248, 255)],
  ['gold', color_rgb(255, 215, 0)],
  ['goldenrod', color_rgb(218, 165, 32)],
  ['gray', color_rgb(128, 128, 128)],
  ['green', color_rgb(0, 128, 0)],
  ['greenyellow', color_rgb(173, 255, 47)],
  ['honeydew', color_rgb(240, 255, 240)],
  ['hotpink', color_rgb(255, 105, 180)],
  ['indianred', color_rgb(205, 92, 92)],
  ['indigo', color_rgb(75, 0, 130)],
  ['ivory', color_rgb(255, 255, 240)],
  ['khaki', color_rgb(240, 230, 140)],
  ['lavender', color_rgb(230, 230, 250)],
  ['lavenderblush', color_rgb(255, 240, 245)],
  ['lawngreen', color_rgb(124, 252, 0)],
  ['lemonchiffon', color_rgb(255, 250, 205)],
  ['lightblue', color_rgb(173, 216, 230)],
  ['lightcoral', color_rgb(240, 128, 128)],
  ['lightcyan', color_rgb(224, 255, 255)],
  ['lightgoldenrodyellow', color_rgb(250, 250, 210)],
  ['lightgray', color_rgb(211, 211, 211)],
  ['lightgreen', color_rgb(144, 238, 144)],
  ['lightpink', color_rgb(255, 182, 193)],
  ['lightsalmon', color_rgb(255, 160, 122)],
  ['lightseagreen', color_rgb(32, 178, 170)],
  ['lightskyblue', color_rgb(135, 206, 250)],
  ['lightslategray', color_rgb(119, 136, 153)],
  ['lightsteelblue', color_rgb(176, 196, 222)],
  ['lightyellow', color_rgb(255, 255, 224)],
  ['lime', color_rgb(0, 255, 0)],
  ['limegreen', color_rgb(50, 205, 50)],
  ['linen', color_rgb(250, 240, 230)],
  ['magenta', color_rgb(255, 0, 255)],
  ['maroon', color_rgb(128, 0, 0)],
  ['mediumaquamarine', color_rgb(102, 205, 170)],
  ['mediumblue', color_rgb(0, 0, 205)],
  ['mediumorchid', color_rgb(186, 85, 211)],
  ['mediumpurple', color_rgb(147, 112, 219)],
  ['mediumseagreen', color_rgb(60, 179, 113)],
  ['mediumslateblue', color_rgb(123, 104, 238)],
  ['mediumspringgreen', color_rgb(0, 250, 154)],
  ['mediumturquoise', color_rgb(72, 209, 204)],
  ['mediumvioletred', color_rgb(199, 21, 133)],
  ['midnightblue', color_rgb(25, 25, 112)],
  ['mintcream', color_rgb(245, 255, 250)],
  ['mistyrose', color_rgb(255, 228, 225)],
  ['moccasin', color_rgb(255, 228, 181)],
  ['navajowhite', color_rgb(255, 222, 173)],
  ['navy', color_rgb(0, 0, 128)],
  ['oldlace', color_rgb(253, 245, 230)],
  ['olive', color_rgb(128, 128, 0)],
  ['olivedrab', color_rgb(107, 142, 35)],
  ['orange', color_rgb(255, 165, 0)],
  ['orangered', color_rgb(255, 69, 0)],
  ['orchid', color_rgb(218, 112, 214)],
  ['palegoldenrod', color_rgb(238, 232, 170)],
  ['palegreen', color_rgb(152, 251, 152)],
  ['paleturquoise', color_rgb(175, 238, 238)],
  ['palevioletred', color_rgb(219, 112, 147)],
  ['papayawhip', color_rgb(255, 239, 213)],
  ['peachpuff', color_rgb(255, 218, 185)],
  ['peru', color_rgb(205, 133, 63)],
  ['pink', color_rgb(255, 192, 203)],
  ['plum', color_rgb(221, 160, 221)],
  ['powderblue', color_rgb(176, 224, 230)],
  ['purple', color_rgb(128, 0, 128)],
  ['rebeccapurple', color_rgb(102, 51, 153)],
  ['red', color_rgb(255, 0, 0)],
  ['rosybrown', color_rgb(188, 143, 143)],
  ['royalblue', color_rgb(65, 105, 225)],
  ['saddlebrown', color_rgb(139, 69, 19)],
  ['salmon', color_rgb(250, 128, 114)],
  ['sandybrown', color_rgb(244, 164, 96)],
  ['seagreen', color_rgb(46, 139, 87)],
  ['seashell', color_rgb(255, 245, 238)],
  ['sienna', color_rgb(160, 82, 45)],
  ['silver', color_rgb(192, 192, 192)],
  ['skyblue', color_rgb(135, 206, 235)],
  ['slateblue', color_rgb(106, 90, 205)],
  ['slategray', color_rgb(112, 128, 144)],
  ['snow', color_rgb(255, 250, 250)],
  ['springgreen', color_rgb(0, 255, 127)],
  ['steelblue', color_rgb(70, 130, 180)],
  ['tan', color_rgb(210, 180, 140)],
  ['teal', color_rgb(0, 128, 128)],
  ['thistle', color_rgb(216, 191, 216)],
  ['tomato', color_rgb(255, 99, 71)],
  ['turquoise', color_rgb(64, 224, 208)],
  ['violet', color_rgb(238, 130, 238)],
  ['wheat', color_rgb(245, 222, 179)],
  ['white', color_rgb(255, 255, 255)],
  ['whitesmoke', color_rgb(245, 245, 245)],
  ['yellow', color_rgb(255, 255, 0)],
  ['yellowgreen', color_rgb(154, 205, 50)]
])

/**
 * The `grey` spellings, mapped to the `gray` ones they name (#757). CSS has
 * both and Scamper's table has only the latter, so `"dimgrey"` was not a
 * colour at all.
 *
 * Derived from the table rather than listed: exactly the seven names holding
 * `gray` have a `grey` twin in CSS, and no name holds `grey`, so this cannot
 * fall out of step with `namedCssColors`.
 *
 * Deliberately *beside* the table and not in it. `color_rgbToColorName` walks
 * the table in order and answers the first nearest name, so an alias entered
 * there would be a tie it could pick -- `(color->color-name (rgb 128 128 128))`
 * would start answering `"grey"`. An alias is a way to write a colour, not
 * another colour, so it is accepted as input and never handed back.
 */
const greySpellings = new Map<string, string>(
  Array.from(namedCssColors.keys())
    .filter((name) => name.includes('gray'))
    .map((name) => [name.replace('gray', 'grey'), name]),
)

/**
 * The table's own name for `name`, or undefined if it names no colour.
 * Lower-cased for the reason `color_isColorName` always has been: #154, where
 * the guard accepted "RED" and the lookup then missed it.
 */
function canonicalColorName(name: string): string | undefined {
  const lowered = name.toLowerCase()
  return namedCssColors.has(lowered) ? lowered : greySpellings.get(lowered)
}

export function color_isColorName(v: L.Value): boolean {
  return typeof v === 'string' && canonicalColorName(v) !== undefined
}

export function color_allColorNames(): L.List {
  return L.mkList(...Array.from(namedCssColors.keys()))
}

export function color_findColors(name: string): L.List {
  const query = name.toLowerCase()
  // Searching "grey" finds the greys, which is the search a student who
  // cannot find one actually tries (#757). It answers the table's own
  // spelling, so what comes back is the name `color->color-name` will use.
  //
  // Only a query that spells out `grey` consults the alias, or the substring
  // search leaks: `gray` holds no `e`, so an unconditional check made
  // `(find-colors "e")` -- and worse, `(find-colors "re")`, hunting for the
  // reds -- answer with the whole grey family.
  const spelledGrey = query.includes('grey')
  const results = []
  for (const [key, _value] of namedCssColors) {
    // Walking the table rather than the aliases is what keeps a query like
    // "slate" -- which matches `slategray` directly *and* through its alias --
    // from listing each of the three twice.
    if (
      key.includes(query) ||
      (spelledGrey && key.replace('gray', 'grey').includes(query))
    ) {
      results.push(key)
    }
  }
  return L.mkList(...results)
}

/**
 * The named color closest to `rgb`, by `color_rgbDistance` -- which ignores
 * alpha, so only the hue is matched and `describe-color` is left to say how
 * transparent the color is.
 *
 * Seeded with white and comparing strictly, so a tie is won by the earlier
 * name in the table and by white against any equal candidate, matching csc151.
 * Needed because a shape stores its color as an `Rgb`: the name a student wrote
 * is gone by the time a description is generated, so it is recovered here.
 */
export function color_rgbToColorName(rgb: Rgb): string {
  let name = 'white'
  let distance = color_rgbDistance(color_rgb(255, 255, 255, 255), rgb)
  for (const [candidate, candidateRgb] of namedCssColors) {
    const candidateDistance = color_rgbDistance(candidateRgb, rgb)
    if (candidateDistance < distance) {
      name = candidate
      distance = candidateDistance
    }
  }
  return name
}

/**
 * The named color closest to `v`; the name itself when `v` is already one.
 * A `grey` spelling answers with its `gray` one (#757): an alias is a way to
 * write a color, not a second name for it, so `(describe-color "dimgrey")`
 * and `(describe-color (circle 20 "solid" "dimgrey"))` agree -- a shape
 * stores an `Rgb` and so comes back through `color_rgbToColorName`.
 */
export function color_colorToColorName(v: L.Value): string {
  const named = typeof v === 'string' ? canonicalColorName(v) : undefined
  return named ?? color_rgbToColorName(color_colorToRgb(v))
}

/** How transparent a color is, as a describe-color prefix; '' when opaque. */
function alphaDescription(alpha: number): string {
  if (alpha <= 64) { return 'mostly-transparent ' }
  if (alpha <= 128) { return 'semi-transparent ' }
  if (alpha <= 192) { return 'semi-opaque ' }
  if (alpha <= 254) { return 'mostly-opaque ' }
  return ''
}

/**
 * `v` in words, e.g. "red", "semi-transparent blue", or "approximately red"
 * when the nearest name is not an exact match. This is what puts a color into
 * the descriptions shapes generate for themselves.
 */
export function color_describeColor(v: L.Value): string {
  const rgb = color_colorToRgb(v)
  if (rgb.alpha === 0) { return 'transparent' }
  const name = color_colorToColorName(v)
  const named = color_colorNameToRgb(name)
  const prefix =
    rgb.red === named.red && rgb.green === named.green && rgb.blue === named.blue
      ? ''
      : 'approximately '
  return `${alphaDescription(rgb.alpha)}${prefix}${name}`
}

/***** Color Strings **********************************************************/

function fracToPercentString(n: number, m: number): string {
  return `${Math.trunc(n/m * 100)}%`
}

/** `rgba` as CSS writes it, for a canvas, a stylesheet or a chart. */
export function color_rgbToCss (rgba: Rgb): string {
  return `rgb(${rgba.red}  ${rgba.green}  ${rgba.blue} / ${fracToPercentString(rgba.alpha, 255)})`
}

export function color_rgbToString (rgba: Rgb): string {
  return TextRenderer.render(rgba)
}

export function color_colorToString (v: L.Value): string {
  return color_rgbToString(color_colorToRgb(v))
}

/***** RGB hex strings ********************************************************/

export function color_componentToHex (c: number): string {
  return Math.round(c).toString(16).padStart(2, '0')
}

export function color_rgbToHex (rgba: Rgb): string {
  return [rgba.red, rgba.green, rgba.blue].map(color_componentToHex).join('')
}

export function color_colorToHex (v: L.Value): string {
  return color_rgbToHex(color_colorToRgb(v))
}

export function color_hexToComponent (hex: string): number {
  if (!/^[0-9a-f]{2}$/i.test(hex)) {
    throw new L.ScamperError('Runtime', `expected two hex digits, received ${MessageRenderer.render(hex)}`)
  }
  return parseInt(hex, 16)
}

export function color_hexToRgb (hex: string): Rgb {
  if (!/^[0-9a-f]{6}$/i.test(hex)) {
    throw new L.ScamperError('Runtime', `expected six hex digits, received ${MessageRenderer.render(hex)}`)
  }
  return color_rgb(
    color_hexToComponent(hex.slice(0, 2)),
    color_hexToComponent(hex.slice(2, 4)),
    color_hexToComponent(hex.slice(4, 6)),
  )
}

/***** HSV colors *************************************************************/

export interface Hsv extends L.Struct {
  [L.structKind]: 'hsv'
  hue: number,
  saturation: number,
  value: number,
  alpha: number
}

// N.B., checks the components for the same reason `color_isRgb` does.
export function color_isHsv(v: L.Value): v is Hsv {
  return L.isStructKind<Hsv>(v, 'hsv') &&
    L.isNumber(v.hue) && L.isNumber(v.saturation) && L.isNumber(v.value) && L.isNumber(v.alpha)
}

// hsv

export function color_hsv(...args: number[]): Hsv {
  if (args.length !== 3 && args.length !== 4) {
    throw new L.ScamperError('Runtime', `expected 3 or 4 arguments, received ${args.length}`)
  }
  
  if (args[0] < 0 || args[0] > 360) {
    throw new L.ScamperError('Runtime', `expected hue to be an angle between 0 and 360, received ${MessageRenderer.render(args[0])}`)
  }
  const hue = args[0]

  if (args[1] < 0 || args[1] > 100) {
    throw new L.ScamperError('Runtime', `expected saturation to be a percentage between 0 and 100, received ${MessageRenderer.render(args[1])}`)
  }
  const saturation = args[1]

  if (args[2] < 0 || args[2] > 100) {
    throw new L.ScamperError('Runtime', `expected value to be a percentage between 0 and 100, received ${MessageRenderer.render(args[2])}`)
  }
  const value = args[2]

  // `hsv` takes 3 arguments or 4, so args[3] really can be absent -- the rule
  // only calls this dead because `noUncheckedIndexedAccess` is off and the
  // element type therefore reads as `number` (#154).
  // eslint-disable-next-line @typescript-eslint/no-unnecessary-condition
  if (args[3] !== undefined && (args[3] < 0 || args[3] > 255)) {
    throw new L.ScamperError('Runtime', `expected alpha to be between 0 and 255, received ${MessageRenderer.render(args[3])}`)
  }
  const alpha = args[3] ?? 255
  return ({
    [L.scamperTag]: 'struct', [L.structKind]: 'hsv',
    hue, saturation, value, alpha
  })
}

export function color_hsvHue(hsv: Hsv): number {
  return hsv.hue
}

export function color_hsvSaturation(hsv: Hsv): number {
  return hsv.saturation
}

export function color_hsvValue(hsv: Hsv): number {
  return hsv.value
}

export function color_hsvAlpha(hsv: Hsv): number {
  return hsv.alpha
}

export function color_hsvComplement(h: Hsv): Hsv {
  return color_hsv((h.hue + 180) % 360, h.saturation, h.value, h.alpha)
}

// N.B., translated from the csc151 mediascheme implementation:
// https://github.com/grinnell-cs/csc151/blob/8dbcc594fbb5e3579e08ccc897c5fba7d973b779/colors.rkt#L379

export function color_rgbHue(r: Rgb): number {
  return rgbHueHelper(r.red, r.green, r.blue)
}

function rgbHueHelper(r: number, g: number, b: number): number {
  return rgbHueHelper2(Math.max(r, g, b), Math.min(r, g, b), r, g, b)
}

function rgbHueHelper2(max: number, min: number, r: number, g: number, b: number): number {
  if (max - min === 0) {
    // N.B., a grey has no hue, and csc151 answers with a random one rather than
    // picking a convention -- `(random 360)` at colors.rkt:390 of the commit
    // linked above. Kept verbatim so this function agrees with the library it
    // was translated from, but it is worth knowing: `rgb-hue`, and `color-hue`
    // which calls it, are the only procedures here that answer differently on
    // each call, which is a strange thing for a teaching language to do, and
    // `(rgb-hue (rgb 5 5 5))` twice gives two different numbers.
    //
    // The translation is *not* exact, and the difference is Scamper's, not
    // csc151's: Racket's `(random 360)` yields an integer -- its docstring
    // promises "Integers [0..360]" -- where this yields a float. So the branches
    // below round through fixHue and this one does not, which is why a grey's
    // hue comes back as 174.3359407796572 while a red's comes back as 0.
    return Math.random() * 360
  } else if (max === r) {
    return fixHue((g - b) / (max - min))
  } else if (max === g) {
    return fixHue(2 + (b - r) / (max - min))
  } else {
    return fixHue(4 + (r - g) / (max - min))
  }
}

function fixHue(h: number): number {
  return Math.round(60 * (h < 0 ? h + 6 : h))
}

export function color_rgbSaturation(r: Rgb): number {
  return rgbSaturationHelper(Math.min(r.red, r.green, r.blue),
                             Math.max(r.red, r.green, r.blue))
}

function rgbSaturationHelper(min: number, max: number): number {
  return max === 0 ? 0 : 100 * ((max - min) / max)
}

export function color_rgbValue(r: Rgb): number {
  return Math.round(100 * (Math.max(r.red, r.green, r.blue) / 255))
}

export function color_rgbToHsv(r: Rgb) {
  const ret = colorsys.rgbToHsv(r.red, r.green, r.blue)
  return color_hsv(ret.h, ret.s, ret.v, r.alpha)
}

export function color_hsvToString(hsv: Hsv): string {
  return TextRenderer.render(hsv)
}

/***** Other predicates *******************************************************/

// color?

/***** Color conversion *******************************************************/

export function color_colorNameToRgb(name: string): Rgb {
  // Resolved through `canonicalColorName`, which lower-cases and accepts a
  // `grey` spelling. It must agree with `color_isColorName` exactly: before
  // #154 the guard lower-cased and the lookup did not, so "RED" passed the
  // guard, missed the table, and the non-null assertion handed back an
  // undefined typed as an Rgb.
  const canonical = canonicalColorName(name)
  const rgb = canonical === undefined ? undefined : namedCssColors.get(canonical)
  if (rgb === undefined) {
    throw new L.ScamperError('Runtime', `unknown color name ${MessageRenderer.render(name)}`)
  }
  return rgb
}

export function color_hsvToRgb(hsv: Hsv): Rgb {
  // Not colorsys's hsvToRgb, which rounds down (#843). A component is brightest
  // within 60 degrees of its own hue and darkest 120 or more away, and changes
  // evenly in between. The division comes last, so that whole numbers stay exact.
  const component = (ownHue: number): number => {
    const turn = Math.abs(hsv.hue - ownHue)
    const distance = Math.min(turn, 360 - turn)
    const darkness = Math.min(Math.max(distance - 60, 0), 60)
    return Math.round((255 * hsv.value * (6000 - hsv.saturation * darkness)) / 600000)
  }
  return color_rgb(component(0), component(120), component(240), hsv.alpha)
}

/***** Color components *******************************************************/

export function color_colorRed (v: L.Value): number {
  return color_colorToRgb(v).red
}

export function color_colorGreen (v: L.Value): number {
  return color_colorToRgb(v).green
}

export function color_colorBlue (v: L.Value): number {
  return color_colorToRgb(v).blue
}

export function color_colorAlpha (v: L.Value): number {
  return color_colorToRgb(v).alpha
}

/***** Miscellaneous procedures ***********************************************/

export const color_transparentConst = color_rgb(0, 0, 0, 0)

export function color_colorEqualQ (v1: L.Value, v2: L.Value): boolean {
  return L.equals(color_colorToRgb(v1), color_colorToRgb(v2))
}

export function color_colorToList (v: L.Value): L.List {
  const { red, green, blue, alpha } = color_colorToRgb(v)
  return L.vectorToList([red, green, blue, alpha])
}

/***** Color transformations **************************************************/

export function color_rgbDarker(rgba: Rgb): Rgb {
  return color_rgb(
    Math.max(0, rgba.red - 16),
    Math.max(0, rgba.green - 16),
    Math.max(0, rgba.blue - 16),
    rgba.alpha
  )
}

export function color_rgbLighter(rgba: Rgb): Rgb {
  return color_rgb(
    Math.min(255, rgba.red + 16),
    Math.min(255, rgba.green + 16),
    Math.min(255, rgba.blue + 16),
    rgba.alpha
  )
}

export function color_rgbRedder(rgba: Rgb): Rgb {
  return color_rgb(
    Math.min(255, rgba.red + 32),
    Math.max(0, rgba.green - 16),
    Math.max(0, rgba.blue - 16),
    rgba.alpha
  )
}

export function color_rgbBluer(rgba: Rgb): Rgb {
  return color_rgb(
    Math.max(0, rgba.red - 16),
    Math.max(0, rgba.green - 16),
    Math.min(255, rgba.blue + 32),
    rgba.alpha
  )
}

export function color_rgbGreener(rgba: Rgb): Rgb {
  return color_rgb(
    Math.max(0, rgba.red - 16),
    Math.min(255, rgba.green + 32),
    Math.max(0, rgba.blue - 16),
    rgba.alpha
  )
}

export function color_rgbPseudoComplement(rgba: Rgb): Rgb {
  return color_rgb(
    255 - rgba.red,
    255 - rgba.green,
    255 - rgba.blue,
    rgba.alpha
  )
}

export function color_rgbComplement(rgba: Rgb): Rgb {
  return color_hsvToRgb(color_hsvComplement(color_rgbToHsv(rgba)))
}

export function color_rgbGreyscale(rgba: Rgb): Rgb {
  // Rounded, since the Rec.601 weights are floating point: an already-grey
  // color like (32, 32, 32) otherwise comes back as 31.999999999999996, which
  // truncation would turn into 31 (#609).
  const avg = Math.round(0.30 * rgba.red + 0.59 * rgba.green + 0.11 * rgba.blue)
  return color_rgb(avg, avg, avg, rgba.alpha)
}

export function color_rgbPhaseshift(rgba: Rgb): Rgb {
  const shift = 128
  return color_rgb(
    (rgba.red + shift) % 256,
    (rgba.green + shift) % 256,
    (rgba.blue + shift) % 256,
    rgba.alpha
  )
}

export function color_rgbRotateComponents(rgba: Rgb): Rgb {
  return color_rgb(rgba.green, rgba.blue, rgba.red, rgba.alpha)
}

export function color_rgbThin(rgba: Rgb): Rgb {
  return color_rgb(
    rgba.red,
    rgba.green,
    rgba.blue,
    Math.max(0, rgba.alpha - 32)
  )
}

export function color_rgbThicken(rgba: Rgb): Rgb {
  return color_rgb(
    rgba.red,
    rgba.green,
    rgba.blue,
    Math.min(255, rgba.alpha + 32)
  )
}

/***** Color combinations *****************************************************/

export function color_rgbAdd(rgba1: Rgb, rgba2: Rgb): Rgb {
  return color_rgb(
    Math.min(255, rgba1.red + rgba2.red),
    Math.min(255, rgba1.green + rgba2.green),
    Math.min(255, rgba1.blue + rgba2.blue),
    rgba1.alpha
  )
}

export function color_rgbSubtract(rgba1: Rgb, rgba2: Rgb): Rgb {
  return color_rgb(
    Math.max(0, rgba1.red - rgba2.red),
    Math.max(0, rgba1.green - rgba2.green),
    Math.max(0, rgba1.blue - rgba2.blue),
    rgba1.alpha
  )
}

/** The midpoint of two components, rounded so it stays a whole number (#609). */
function midpoint(a: number, b: number): number {
  return Math.round((a + b) / 2)
}

export function color_rgbAverage(rgba1: Rgb, rgba2: Rgb): Rgb {
  return color_rgb(
    midpoint(rgba1.red, rgba2.red),
    midpoint(rgba1.green, rgba2.green),
    midpoint(rgba1.blue, rgba2.blue),
    midpoint(rgba1.alpha, rgba2.alpha)
  )
}

/***** Exports ****************************************************************/

// Generic colors

// RGB(A) colors

// Color names

// Color strings

// RGB hex strings

// HSV colors

// Other predicates

// Color conversion

// Color components

// Miscellaneous procedures

// Color transformations

// Color combinations
