<script setup lang="ts">
/** The text of a file that students edit, to look around in while they do (#904). */
import { EditorView } from '@codemirror/view'
import { onMounted, onUnmounted, ref, watch } from 'vue'

import { modeFor } from '../web/codemirror/modes'
import { mkPreviewState } from '../web/codemirror/watched-editor'
import type { PreviewedFile } from './use-previewed-file'
import { indexOf } from './watched-file'

const props = defineProps<{
  file: PreviewedFile
  /** Where to begin, as `Group` has it, if that is in this file. */
  place: string | null
}>()

const container = ref<HTMLDivElement | null>(null)
let view: EditorView | null = null

onMounted(() => {
  if (container.value === null) return
  const { text, name, awareness } = props.file
  const at = (props.place === null ? null : indexOf(props.place, text)) ?? 0
  view = new EditorView({
    state: mkPreviewState(text, modeFor(name.value), {
      at, awareness, label: () => `${name.value}, only to look at`,
    }),
    parent: container.value,
    scrollTo: EditorView.scrollIntoView(at, { y: 'center' }),
  })
})
watch(() => props.file.name.value, () => { view?.dispatch({}) })
onUnmounted(() => { view?.destroy() })

defineExpose({ focus: () => { view?.focus() } })
</script>

<template>
  <div ref="container" class="previewed"></div>
</template>

<style scoped>
.previewed {
  flex: 1;
  min-width: 0;
  overflow: hidden;
  border: 1px solid var(--border-muted);
  border-radius: var(--radius-md);
}

:deep(.cm-editor) {
  height: 100%;
}

:deep(.cm-scroller) {
  font-family: var(--font-mono);
  font-size: var(--text-md);
}
</style>
