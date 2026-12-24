<script setup lang="ts">
import { inject, ref, shallowRef } from 'vue'
import * as L from '../../../lpm'
import { ReactiveFileChooser } from '../files'
import { RenderOptionsKey } from '../../../lpm/renderers/vue/render-options'
import ValueRenderer from '../../../lpm/renderers/vue/ValueRenderer.vue'
import type { ProgramRenderers } from '../../../lpm/program-renderers'

const props = defineProps<{ value: ReactiveFileChooser }>()

// `shallowRef` rather than `ref`: a Scamper `Value` is a deeply recursive
// union, and Vue's reactive unwrapping cannot instantiate it. Nothing here
// mutates the value in place, so shallow is also what is wanted.
const result = shallowRef<L.Value>(null)
const options = inject(RenderOptionsKey, null)
const program = shallowRef<ProgramRenderers>()
const isLoading = ref(false)

function onFileChange(event: Event) {
  const input = event.target as HTMLInputElement
  if (input.files !== null && input.files.length > 0) {
    isLoading.value = true
    const reader = new FileReader()
    reader.onload = (e) => {
      if (e.target !== null) {
        // `readAsText` below, so the result is text rather than bytes.
        const text: string = e.target.result as string
        // Run the callback as a fiber (JS can no longer call the closure) and
        // render its result in the widget; a callback error surfaces in the
        // output pane instead. Through the run the *value* carries, since this
        // fires long after the step that made it and Vue mounts us later still
        // -- resolving a run here would find the foreground one, or none at
        // all on a reading page (#397).
        props.value[L.runField].spawn(props.value.callback, [text], (r) => {
          result.value = r
          program.value = options?.value.program?.forAnother()
          isLoading.value = false
        })
      } else {
        isLoading.value = false
      }
    }
    reader.readAsText(input.files[0])
  } else {
    result.value = null
  }
}
</script>

<template>
  <div>
    <input type="file" @change="onFileChange" />
    <br />
    <div v-if="isLoading">Loading...</div>
    <div v-else-if="result !== null">
      <ValueRenderer :value="result" :program="program" />
    </div>
  </div>
</template>
