import VueRenderer from '../../../lpm/renderers/vue.js'
import { isSuiteOutput, isTestResult } from './json.js'
import GradescopeResultsRenderer from './GradescopeResultsRenderer.vue'

VueRenderer.registerCustomRenderer(
  (v) => isTestResult(v) || isSuiteOutput(v),
  () => GradescopeResultsRenderer,
  'default',
  'text',
)
