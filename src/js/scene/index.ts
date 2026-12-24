import * as L from '../../lpm'
import { Rgb, color_isRgb } from '../image/color.js'
import { pixelAt, pixelsOf } from './paint.js'
import { isPlacement, isScene, Scene } from './scene.js'

export function scene_sceneQ(v: L.Value): boolean {
  return isScene(v)
}

export function scene_placementQ(v: L.Value): boolean {
  return isPlacement(v)
}

/** Whether `v` is a vector of rgb values. There is no other type for pixels. */
export function scene_pixelsQ(v: L.Value): boolean {
  return L.isArray(v) && v.every(color_isRgb)
}

/** @returns a copy of `pixels` that nothing can change. */
export function scene_frozenCopy(pixels: Rgb[]): Rgb[] {
  const copy = pixels.slice()
  Object.freeze(copy)
  return copy
}

export function scene_sceneToPixels(scene: Scene): Rgb[] {
  return pixelsOf(scene)
}

export function scene_sceneGetPixel(scene: Scene, x: number, y: number): Rgb {
  return pixelAt(scene, x, y)
}
