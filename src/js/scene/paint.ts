import * as L from '../../lpm'
import { Rgb, color_rgb } from '../image/color.js'
import { context2d } from '../image/context.js'
import {
  drawing_canvasClass, drawing_drawingHeight, drawing_drawingQ, drawing_drawingWidth, drawing_render
} from '../image/drawing.js'
import {
  Bitmap, Placement, Scene, describeScene, isBitmap, isScene, onlyBitmapOf, placementsOf
} from './scene.js'

/***** Painting ***************************************************************/

/** Paints what `scene` is made of, with its top-left corner at (x, y). */
function paint(canvas: HTMLCanvasElement, scene: Scene, x: number, y: number): void {
  placementsOf(scene).forEach((p) => {
    if (isBitmap(p)) {
      // The browser refuses to copy a picture that has no pixels.
      if (p.width > 0 && p.height > 0) {
        context2d(canvas).drawImage(pictureOf(p), x, y)
      }
      return
    }
    const [left, top] = cornerOf(p)
    if (isScene(p.image)) {
      paintInside(canvas, p.image, x + left, y + top)
    } else if (drawing_drawingQ(p.image)) {
      drawing_render(x + left, y + top, p.image, canvas)
    }
  })
}

/** Where the top-left corner of what `p` places goes. */
function cornerOf(p: Exclude<Placement, Bitmap>): [number, number] {
  const { [L.structKind]: kind, x, y, image } = p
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

/***** Pixels *****************************************************************/

// Canvases that are painted once and kept for as long as the value they show.
// A bitmap's vector is frozen, and no library procedure changes a scene.
const pictures = new WeakMap<Rgb[], HTMLCanvasElement>()
const painted = new WeakMap<Scene, HTMLCanvasElement>()

/** @returns a canvas of the pixels of `bitmap`. */
function pictureOf({ width, height, source }: Bitmap): HTMLCanvasElement {
  if (!L.isArray(source)) { return source }
  let canvas = pictures.get(source)
  if (canvas === undefined) {
    canvas = document.createElement('canvas')
    canvas.width = width
    canvas.height = height
    const ctx = context2d(canvas)
    const image = ctx.createImageData(width, height)
    source.forEach((c, i) => {
      image.data[i * 4] = c.red
      image.data[i * 4 + 1] = c.green
      image.data[i * 4 + 2] = c.blue
      image.data[i * 4 + 3] = c.alpha
    })
    ctx.putImageData(image, 0, 0)
    pictures.set(source, canvas)
  }
  return canvas
}

/**
 * @returns a canvas of what `scene` shows, to read from.
 * @throws ScamperError if the scene has to be painted and there is no browser.
 */
export function canvasOf(scene: Scene): HTMLCanvasElement {
  if (typeof document === 'undefined') {
    throw new L.ScamperError(
      'Runtime',
      'Only a browser can paint the drawings in a scene, so this works on the command line only for a scene made from pixels',
    )
  }
  const bitmap = onlyBitmapOf(scene)
  if (bitmap !== undefined && bitmap.width > 0 && bitmap.height > 0) {
    return pictureOf(bitmap)
  }
  let canvas = painted.get(scene)
  if (canvas === undefined) {
    canvas = sceneToCanvas(scene)
    painted.set(scene, canvas)
  }
  return canvas
}

const TRANSPARENT = color_rgb(0, 0, 0, 0)

/**
 * @returns the pixels of `scene` if nothing has to be painted to know them,
 *          which is so on the command line too. Not a copy.
 */
function knownPixels(scene: Scene): Rgb[] | undefined {
  const { width, height, placements } = scene
  if (placements === null || width === 0 || height === 0) {
    return new Array<Rgb>(width * height).fill(TRANSPARENT)
  }
  const source = onlyBitmapOf(scene)?.source
  return L.isArray(source) ? source : undefined
}

function readPixels(scene: Scene, x: number, y: number, width: number, height: number): Rgb[] {
  const { data } = context2d(canvasOf(scene)).getImageData(x, y, width, height)
  return Array.from({ length: width * height }, (_, i) =>
    color_rgb(data[i * 4], data[i * 4 + 1], data[i * 4 + 2], data[i * 4 + 3]))
}

/** @returns the pixels of `scene`, in a vector that is the caller's to keep. */
export function pixelsOf(scene: Scene): Rgb[] {
  return knownPixels(scene)?.slice() ?? readPixels(scene, 0, 0, scene.width, scene.height)
}

export function pixelAt(scene: Scene, x: number, y: number): Rgb {
  const { width, height, placements } = scene
  // `knownPixels` would make every pixel of an empty scene to find this one.
  if (placements === null || x < 0 || y < 0 || x >= width || y >= height) { return TRANSPARENT }
  return knownPixels(scene)?.[y * width + x] ?? readPixels(scene, x, y, 1, 1)[0]
}
