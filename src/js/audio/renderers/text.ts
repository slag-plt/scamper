import * as L from '../../../lpm'
import MessageRenderer from '../../../lpm/renderers/message.js'
import TextRenderer from '../../../lpm/renderers/text.js'
import { audio_sampleQ, SampleNode } from '../index.js'

/** As text, a sample says only how long it is: it can hold millions of values. */
function renderSample(v: L.Value): string {
  const n = (v as SampleNode).data.length
  return `[sample: ${n} ${n === 1 ? 'value' : 'values'}]`
}

TextRenderer.registerCustomRenderer(audio_sampleQ, renderSample)
MessageRenderer.registerCustomRenderer(audio_sampleQ, renderSample)
