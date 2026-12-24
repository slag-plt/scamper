// Runs under real headless Chromium (see test/vitest.browser.config.ts): the
// boxes `rotate` calculates are checked against the pixels that are painted.
import { describe, expect, test } from 'vitest'
import { mkPair, vectorToList } from '../../src/lpm'
import type { Drawing } from '../../src/js/image/drawing.js'
import {
  drawing_above,
  drawing_besideAlign,
  drawing_clearDrawing,
  drawing_diamond,
  drawing_drawingHeight,
  drawing_drawingWidth,
  drawing_ellipse,
  drawing_outlinedSquare,
  drawing_overlay,
  drawing_overlayOffset,
  drawing_polygon,
  drawing_rectangle,
  drawing_render,
  drawing_rightTriangle,
  drawing_rotate,
  drawing_triangle,
  drawing_wedge,
  drawing_withDash,
} from '../../src/js/image/drawing.js'

// https://github.com/slag-plt/scamper/issues/786

/** Room left around the box, so that anything painted outside it shows up. */
const MARGIN = 10

/** Painted this much larger, so that anti-aliasing blurs less of an edge. */
const SCALE = 4

/** Where `drawing` paints, relative to its own box. */
function inkBounds (drawing: Drawing) {
  const canvas = document.createElement('canvas')
  canvas.width = Math.ceil(drawing_drawingWidth(drawing) + 2 * MARGIN) * SCALE
  canvas.height = Math.ceil(drawing_drawingHeight(drawing) + 2 * MARGIN) * SCALE
  drawing_clearDrawing(canvas)
  const ctx = canvas.getContext('2d')
  if (ctx === null) { throw new Error('no canvas context') }
  ctx.scale(SCALE, SCALE)
  drawing_render(MARGIN, MARGIN, drawing, canvas)
  const { data } = ctx.getImageData(0, 0, canvas.width, canvas.height)
  const bounds = { left: Infinity, top: Infinity, right: -Infinity, bottom: -Infinity }
  for (let i = 0; i < data.length; i += 4) {
    // Everything is drawn in red over white, so ink is where green is missing.
    if (data[i + 1] === 255) { continue }
    const x = (i / 4) % canvas.width
    const y = Math.floor(i / 4 / canvas.width)
    bounds.left = Math.min(bounds.left, x / SCALE - MARGIN)
    bounds.top = Math.min(bounds.top, y / SCALE - MARGIN)
    bounds.right = Math.max(bounds.right, (x + 1) / SCALE - MARGIN)
    bounds.bottom = Math.max(bounds.bottom, (y + 1) / SCALE - MARGIN)
  }
  return bounds
}

const square = drawing_outlinedSquare(40, 'red', 2)
const kite = drawing_overlay(square, drawing_rotate(-30, square))

const drawings: [string, Drawing][] = [
  ['an ellipse', drawing_ellipse(90, 40, 'solid', 'red')],
  ['an outlined ellipse', drawing_ellipse(90, 40, 'outline', 'red', 12)],
  ['an outlined rectangle', drawing_rectangle(60, 30, 'outline', 'red', 8)],
  ['a triangle', drawing_triangle(70, 'solid', 'red')],
  ['an outlined triangle', drawing_triangle(70, 'outline', 'red', 10)],
  ['an outlined right triangle', drawing_rightTriangle(40, 80, 'outline', 'red', 10)],
  ['a diamond', drawing_diamond(40, 70, 'solid', 'red')],
  ['an outlined polygon', drawing_polygon(
    vectorToList([mkPair(5, 5), mkPair(60, 20), mkPair(30, 80)]), 'outline', 'red', 6)],
  ['a narrow wedge', drawing_wedge(60, 50, 'solid', 'red')],
  ['an outlined wide wedge', drawing_wedge(40, 250, 'outline', 'red', 8)],
  ['parts beside each other', drawing_besideAlign('bottom',
    drawing_rectangle(20, 20, 'solid', 'red'), drawing_ellipse(50, 50, 'solid', 'red'))],
  ['a stack', drawing_above(
    drawing_triangle(30, 'solid', 'red'), drawing_rectangle(50, 10, 'solid', 'red'))],
  ['an offset overlay', drawing_overlayOffset(-25, 15,
    drawing_rectangle(20, 20, 'solid', 'red'), drawing_ellipse(40, 40, 'solid', 'red'))],
  ['a square inside with-dash', drawing_withDash(vectorToList([]), square)],
  ['the example from the issue', drawing_overlay(square, drawing_rotate(-30, kite))],
]

describe.each(drawings)('%s fills its box and stays inside it (#786)', (_, drawing) => {
  test.each([0, 17, 45, 90, 137, 200, 300, -60])('turned %i degrees', (angle) => {
    const turned = drawing_rotate(angle, drawing)
    const ink = inkBounds(turned)
    // Within half a pixel on every side: a pixel counts as ink however little of
    // it is covered, and a sharp tip can be too thin to show at its very end.
    const slack = 0.5
    expect(Math.abs(ink.left)).toBeLessThan(slack)
    expect(Math.abs(ink.top)).toBeLessThan(slack)
    expect(Math.abs(ink.right - turned.width)).toBeLessThan(slack)
    expect(Math.abs(ink.bottom - turned.height)).toBeLessThan(slack)
  })
})
