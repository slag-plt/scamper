import * as L from '../../lpm'
import { isPlacement, isScene } from './scene.js'

export function scene_sceneQ(v: L.Value): boolean {
  return isScene(v)
}

export function scene_placementQ(v: L.Value): boolean {
  return isPlacement(v)
}
