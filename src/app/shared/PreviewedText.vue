<script setup lang="ts">
/** The text of a file, only to look around in, also while students edit it (#904). */
import { EditorView } from '@codemirror/view'
import { onMounted, onUnmounted, ref, watch } from 'vue'

import { modeFor } from '../web/codemirror/modes'
import { mkPreviewState } from '../web/codemirror/watched-editor'
import { indexOf, type PreviewedFile } from './use-previewed-file'

const props = defineProps<{
  file: Pick<PreviewedFile, 'name' | 'text' | 'awareness'>
  /** Where to begin, as `Group` has it, if that is in this file. */
  place: string | null
}>()

const container = ref<HTMLDivElement | null>(null)
let view: EditorView | null = null

onMounted(() => {
  if (container.value === null) return
  const { text, name, awareness } = props.file
  const at = props.place === null ? null : indexOf(props.place, text)
  view = new EditorView({
    state: mkPreviewState(text, modeFor(name.value), {
      at: at ?? 0, awareness, label: () => `${name.value}, only to look at`,
    }),
    parent: container.value,
    // Not if it begins at the top, since this scrolls the page as well.
    scrollTo: at === null ? undefined : EditorView.scrollIntoView(at, { y: 'center' }),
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
