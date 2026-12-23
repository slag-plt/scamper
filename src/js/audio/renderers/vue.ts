import * as L from '../../../lpm'
import VueRenderer from '../../../lpm/renderers/vue.js'
import { audio_sampleQ } from '../index.js'
import SampleRenderer from './SampleRenderer.vue'
import AudioPipelineRenderer from './AudioPipelineRenderer.vue'

VueRenderer.registerCustomRenderer(audio_sampleQ, () => SampleRenderer)
VueRenderer.registerCustomRenderer(
  (v) => L.isStructKind(v, 'audio-pipeline'),
  () => AudioPipelineRenderer,
)
