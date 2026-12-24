import * as L from '../../lpm'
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

export type Placement = ImageAt

// A program may define a struct of its own called `scene`, so the fields are
// checked too: a renderer must not take that one for this.
export const isScene = (v: L.Value): v is Scene =>
  L.isStructKind(v, 'scene') && 'width' in v && 'height' in v && 'placements' in v

export const isPlacement = (v: L.Value): v is Placement =>
  (L.isStructKind(v, 'image-at') || L.isStructKind(v, 'image-at/center')) && 'image' in v

export const placementsOf = (scene: Scene): Placement[] =>
  L.listToVector(scene.placements) as Placement[]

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

function describePlacement({ image }: Placement, depth: number): string {
  return isScene(image)
    ? describeScene(image, depth + 1)
    : drawing_drawingQ(image) ? drawing_drawingDescription(image) : 'an image'
}
