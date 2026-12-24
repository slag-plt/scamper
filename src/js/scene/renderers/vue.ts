import VueRenderer from '../../../lpm/renderers/vue.js'
import { isScene } from '../scene.js'
import SceneRenderer from './SceneRenderer.vue'

VueRenderer.registerCustomRenderer(isScene, () => SceneRenderer)
