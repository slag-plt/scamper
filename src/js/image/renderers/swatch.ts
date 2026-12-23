import * as L from '../../../lpm'
import TextRenderer from '../../../lpm/renderers/text.js'
import { Hsv, Rgb, color_colorToRgb, color_isRgb, color_rgb, color_rgbToString } from '../color.js'

// How a color swatch is painted (issue #456). This is presentation, so it
// lives with the renderers rather than in `color.ts`, which mirrors the
// library surface students call.

/**
 * The opaque ground a swatch is painted over. It is fixed white rather than
 * the page's own background so that a swatch carries its own ground: it looks
 * the same in both themes, and nothing has to be re-rendered when the theme is
 * toggled.
 */
const swatchBacking: Rgb = color_rgb(255, 255, 255, 255)

/**
 * Composites `color` over `swatchBacking` by its alpha, giving the opaque
 * color the swatch is actually painted in.
 */
function swatchFill (color: Rgb): Rgb {
  const alpha = color.alpha / 255
  const over = (c: number, backing: number) =>
    Math.round(alpha * c + (1 - alpha) * backing)
  return color_rgb(
    over(color.red, swatchBacking.red),
    over(color.green, swatchBacking.green),
    over(color.blue, swatchBacking.blue),
    255
  )
}

/**
 * `color` as the call that makes it, alpha included, e.g. `(rgb 255 128 0 255)`.
 * Not `TextRenderer` on the whole value: an rgb's struct is named `rgba`, which
 * is not a procedure.
 */
export function swatchLabel (color: Rgb | Hsv): string {
  const constructor = color_isRgb(color) ? 'rgb' : 'hsv'
  const components = L.getFieldsOfStruct(color).map((f) => TextRenderer.render(color[f]))
  return `(${[constructor, ...components].join(' ')})`
}

/** A square the size of a letter, so that a color sits in a line of code. */
export function swatchStyle (color: Rgb | Hsv) {
  return {
    display: 'inline-block',
    boxSizing: 'border-box',
    width: '1em',
    height: '1em',
    verticalAlign: 'middle',
    // A page that embeds the widget has no `--border`, and white needs an edge.
    border: '1px solid var(--border, #888)',
    backgroundColor: color_rgbToString(swatchFill(color_colorToRgb(color))),
    // High-contrast modes and printing would otherwise drop the color.
    forcedColorAdjust: 'none',
    printColorAdjust: 'exact'
  } as const
}
