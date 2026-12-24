import * as L from '../../lpm'
import TextRenderer from '../../lpm/renderers/text.js'
import { Rgb } from '../image/color.js'
import { Drawing, drawing_drawingDescription, drawing_drawingQ } from '../image/drawing.js'

/**
 * The structs of src/lib/scene.scm, and their descriptions. Nothing here needs
 * a browser; painting a scene does, and is in paint.ts.
 *
 * Neither file is re-exported whole by index.ts, whose exports all become
 * `js-var` bindings.
 */

export interface Scene extends L.Struct {
  [L.structKind]: 'scene',
  width: number,
  height: number,
  placements: L.List
}

interface ImageAt extends L.Struct {
  [L.structKind]: 'image-at' | 'image-at/center',
  x: number,
  y: number,
  image: Drawing | Scene
}

/** Pixels a program gave, as a frozen copy of its vector, or a picture read from a file. */
export interface Bitmap extends L.Struct {
  [L.structKind]: 'bitmap',
  width: number,
  height: number,
  source: Rgb[] | HTMLCanvasElement
}

export type Placement = ImageAt | Bitmap

// A program may define a struct of its own called `scene`, so the fields are
// checked too: a renderer must not take that one for this.
export const isScene = (v: L.Value): v is Scene =>
  L.isStructKind(v, 'scene') && 'width' in v && 'height' in v &&
  'placements' in v && L.isList(v.placements)

export const isBitmap = (v: L.Value): v is Bitmap =>
  L.isStructKind(v, 'bitmap') && 'source' in v

// Its pixels can number in the hundreds of thousands, and a trace writes out
// every value at every step. A message is cut short anyway, so it shows them.
TextRenderer.registerCustomRenderer(isBitmap, (v) => {
  const { width, height } = v as Bitmap
  return `[Picture: ${width} by ${height}]`
})

export const isPlacement = (v: L.Value): v is Placement =>
  isBitmap(v) ||
  (L.isStructKind(v, 'image-at') || L.isStructKind(v, 'image-at/center')) && 'image' in v

export const placementsOf = (scene: Scene): Placement[] =>
  L.listToVector(scene.placements) as Placement[]

/** @returns the bitmap that is all there is to `scene`, if there is one. */
export function onlyBitmapOf(scene: Scene): Bitmap | undefined {
  const [first, ...rest] = placementsOf(scene)
  return rest.length === 0 && isBitmap(first) &&
    first.width === scene.width && first.height === scene.height
    ? first
    : undefined
}

const mkScene = (width: number, height: number, placements: L.List): Scene =>
  L.mkStruct('scene', ['width', 'height', 'placements'], [width, height, placements]) as Scene

/** A scene of no size. */
export const emptyScene = mkScene(0, 0, null)

/** @returns a scene of `picture`'s size that shows it. */
export function pictureToScene(picture: HTMLCanvasElement): Scene {
  const { width, height } = picture
  const bitmap = L.mkStruct('bitmap', ['width', 'height', 'source'], [width, height, picture])
  return mkScene(width, height, L.mkList(bitmap))
}

/***** Descriptions ***********************************************************/

// How far a description goes, for the reasons drawing.ts gives for its own caps.
const maxDepth = 2
const maxDescribed = 6

/** What `scene` shows, in words: the alt text of the canvas it is painted on. */
export function describeScene(scene: Scene, depth = 0): string {
  const size = `with width ${scene.width} and height ${scene.height}`
  const placements = placementsOf(scene)
  if (placements.length === 0) { return `an empty scene ${size}` }
  if (depth === maxDepth) { return `a scene ${size} of ${placements.length} images` }
  const described = placements.slice(0, maxDescribed)
    .map((p) => describePlacement(p, depth))
    .join(', ')
  const remaining = placements.length - maxDescribed
  return `a scene ${size} (${described}${remaining > 0 ? `, and ${remaining} more` : ''})`
}

function describePlacement(p: Placement, depth: number): string {
  if (isBitmap(p)) { return 'a picture' }
  const { image } = p
  return isScene(image)
    ? describeScene(image, depth + 1)
    : drawing_drawingQ(image) ? drawing_drawingDescription(image) : 'an image'
}
