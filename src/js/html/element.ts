import * as L from '../../lpm'
import { Drawing, drawing_drawingQ, drawing_renderer } from '../image/drawing.js'
import { sceneToCanvas } from '../scene/paint.js'
import { isScene } from '../scene/scene.js'

/**
 * @returns `v` as an element to put on a page: an HTML element as it is, and a
 *          drawing or a scene as a canvas that shows it. Undefined for any
 *          other value.
 */
export function toElement(v: L.Value): HTMLElement | undefined {
  if (isScene(v)) { return sceneToCanvas(v) }
  if (drawing_drawingQ(v)) { return drawing_renderer(v as Drawing) }
  return typeof HTMLElement !== 'undefined' && v instanceof HTMLElement ? v : undefined
}
