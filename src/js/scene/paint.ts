import * as L from '../../lpm'
import { context2d } from '../image/context.js'
import {
  drawing_canvasClass, drawing_drawingHeight, drawing_drawingQ, drawing_drawingWidth, drawing_render
} from '../image/drawing.js'
import { Placement, Scene, describeScene, isScene, placementsOf } from './scene.js'

/** Painting scenes, all of which needs a browser. */

/** Paints what `scene` is made of, with its top-left corner at (x, y). */
function paint(canvas: HTMLCanvasElement, scene: Scene, x: number, y: number): void {
  placementsOf(scene).forEach((p) => {
    const [left, top] = cornerOf(p)
    if (isScene(p.image)) {
      paintInside(canvas, p.image, x + left, y + top)
    } else if (drawing_drawingQ(p.image)) {
      drawing_render(x + left, y + top, p.image, canvas)
    }
  })
}

/** Where the top-left corner of `p`'s image goes. */
function cornerOf({ [L.structKind]: kind, x, y, image }: Placement): [number, number] {
  if (kind === 'image-at') { return [x, y] }
  const [width, height] = isScene(image)
    ? [image.width, image.height]
    : [drawing_drawingWidth(image), drawing_drawingHeight(image)]
  return [x - width / 2, y - height / 2]
}

/** Paints a scene that is part of another, cut off at its own edges. */
function paintInside(canvas: HTMLCanvasElement, scene: Scene, x: number, y: number): void {
  const ctx = context2d(canvas)
  ctx.save()
  ctx.beginPath()
  ctx.rect(x, y, scene.width, scene.height)
  ctx.clip()
  paint(canvas, scene, x, y)
  ctx.restore()
}

/**
 * Makes `canvas` show `scene` and nothing else. All of it happens in this one
 * call, so the browser never puts a half-painted canvas on screen.
 */
export function showScene(canvas: HTMLCanvasElement, scene: Scene): void {
  if (canvas.width === scene.width && canvas.height === scene.height) {
    context2d(canvas).clearRect(0, 0, scene.width, scene.height)
  } else {
    // Giving a canvas a size clears it as well.
    canvas.width = scene.width
    canvas.height = scene.height
  }
  paint(canvas, scene, 0, 0)
  canvas.setAttribute('aria-label', describeScene(scene))
}

/** @returns a new canvas showing `scene`, to put on a page. */
export function sceneToCanvas(scene: Scene): HTMLCanvasElement {
  const canvas = document.createElement('canvas')
  canvas.classList.add(drawing_canvasClass)
  showScene(canvas, scene)
  return canvas
}
