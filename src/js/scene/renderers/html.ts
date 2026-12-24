import HtmlRenderer from '../../../lpm/renderers/html.js'
import { sceneToCanvas } from '../paint.js'
import { isScene, Scene } from '../scene.js'

HtmlRenderer.registerCustomRenderer(isScene, (v) => sceneToCanvas(v as Scene))
