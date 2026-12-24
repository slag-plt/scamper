import VueRenderer from '../../lpm/renderers/vue'
import { isTraceOutput, isTraceStart } from '../../lpm/trace'
import TraceStepRenderer from '../ast-components/TraceStepRenderer.vue'

VueRenderer.registerCustomRenderer(
  (v) => isTraceStart(v) || isTraceOutput(v),
  () => TraceStepRenderer,
  'default',
  'text',
)
