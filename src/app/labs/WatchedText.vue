<script setup lang="ts">
/** The text of a file that students edit, around the place that they last edited (#904). */
import { EditorView } from '@codemirror/view'
import { onMounted, onUnmounted, ref, watch } from 'vue'

import { editsBetween } from '../../live/text'
import { indexOf } from '../shared/use-previewed-file'
import { modeFor } from '../web/codemirror/modes'
import { mkWatchedEditorState, setLastEdit } from '../web/codemirror/watched-editor'
import type { WatchedFile } from './watched-file'

const props = defineProps<{
  file: Pick<WatchedFile, 'text' | 'name'>
  /** Where that is, as `Group` has it. */
  place: string | null
}>()

/**
 * How long after an edit to show it, with all that came in the meantime. At each keystroke,
 * thirty groups would be too much for a slow computer.
 */
const SHOW_AFTER_MS = 1000

const container = ref<HTMLDivElement | null>(null)
let view: EditorView | null = null
let waiting: ReturnType<typeof setTimeout> | undefined

/** Shows the text as it is now, and moves to the place if that can be found in it. */
function show() {
  clearTimeout(waiting)
  waiting = undefined
  if (view === null) return
  const { text } = props.file
  const changes = editsBetween(view.state.doc.toString(), text.toJSON())
  const at = props.place === null ? null : indexOf(props.place, text)
  view.dispatch({ changes, effects: setLastEdit.of(at) })
}

const showSoon = () => { waiting ??= setTimeout(show, SHOW_AFTER_MS) }

onMounted(() => {
  if (container.value === null) return
  const { text, name } = props.file
  view = new EditorView({
    state: mkWatchedEditorState(text.toJSON(), modeFor(name.value)),
    parent: container.value,
  })
  text.observe(showSoon)
  show()
})
watch(() => props.place, show)
onUnmounted(() => {
  clearTimeout(waiting)
  props.file.text.unobserve(showSoon)
  view?.destroy()
  view = null
})
</script>

<template>
  <!-- Thirty of these would speak at each keystroke, and take thirty turns of Tab. -->
  <div ref="container" class="watched" inert></div>
</template>

<style scoped>
.watched {
  overflow: hidden;
}

:deep(.cm-editor) {
  height: 100%;
}

/* It moves by itself. With scroll bars, it would catch the wheel on the way down the page. */
:deep(.cm-scroller) {
  overflow: hidden;
  font-family: var(--font-mono);
  line-height: var(--leading-tight);
}
</style>
