/** Shows what a value is made of, for the `debug` category (#779). */
import { drawValue, isBoxed } from './draw'
import HtmlRenderer from './html'
import VueRenderer from './vue'
import BoxRenderer from './vue/components/BoxRenderer.vue'

HtmlRenderer.registerCustomRenderer(
  isBoxed,
  (v, render, { program }) => drawValue(v, render, undefined, program),
  'debug',
)
VueRenderer.registerCustomRenderer(isBoxed, () => BoxRenderer, 'debug')
