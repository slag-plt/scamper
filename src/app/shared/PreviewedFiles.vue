<script setup lang="ts">
/**
 * The names of files, and the one that is chosen beside them, only to look at. See
 * `use-previewed-file.ts`, and give it a height.
 */
import { computed, nextTick, ref, watch } from 'vue'

import { extensionOf } from '../../fs/fs'
import PreviewedText from './PreviewedText.vue'
import type { PreviewedFile } from './use-previewed-file'

const props = defineProps<{
  names: string[]
  chosen: string | null
  file: PreviewedFile | null
  /** Why it is not shown, if it is not. */
  note: string
  /** Where to begin, as `Group` has it, if that is in this file. */
  place: string | null
  /** Whether the focus begins here, in a dialog. */
  hasFocus?: boolean
}>()

const emit = defineEmits<{ choose: [name: string] }>()

/** Each has an editor of its own, but not a file for each name that it is given. */
const editorKey = computed(() => props.file === null
  ? null
  : `${props.file.text.doc?.guid} ${extensionOf(props.file.name.value)}`)

const pane = ref<HTMLElement | null>(null)
const shown = ref<{ focus: () => void } | null>(null)
// Another editor has the focus if the one before had it, or the empty pane, but does not
// take it from anything else.
watch(editorKey, async () => {
  if (!pane.value?.contains(document.activeElement)) return
  await nextTick()
  ;(shown.value ?? pane.value).focus()
})
</script>

<template>
  <div class="panes">
    <ul class="files" role="list" aria-label="Files">
      <li v-for="name in names" :key="name">
        <button
          type="button"
          class="file"
          :aria-current="name === chosen ? 'true' : undefined"
          @click="emit('choose', name)"
        >{{ name }}</button>
      </li>
    </ul>
    <div ref="pane" class="pane" tabindex="-1" :autofocus="hasFocus">
      <PreviewedText
        v-if="file !== null"
        ref="shown"
        :key="editorKey ?? ''"
        :file="file"
        :place="place"
      />
      <p v-else class="note" role="status">{{ note }}</p>
    </div>
  </div>
</template>

<style scoped>
.panes {
  display: flex;
  gap: var(--space-lg);
}

.files {
  flex: 0 0 12rem;
  margin: 0;
  padding: 0;
  overflow-y: auto;
  list-style: none;
  border: 1px solid var(--border-muted);
  border-radius: var(--radius-md);
}

.file {
  width: 100%;
  padding: var(--space-sm) var(--space-md);
  font: inherit;
  font-size: var(--text-md);
  color: inherit;
  text-align: start;
  overflow-wrap: anywhere;
  background: none;
  border: none;
  cursor: pointer;
}

.file:hover {
  background: var(--surface-hover);
}

.file[aria-current] {
  font-weight: 600;
  color: var(--selected-fg);
  background: var(--selected-bg);
}

.pane {
  display: flex;
  flex: 1;
  min-width: 0;
  min-height: 0;
}

.note {
  margin: 0;
  font-size: 0.9rem;
  opacity: 0.8;
}

@media (max-width: 40rem) {
  .panes {
    flex-direction: column;
  }

  .files {
    flex: 0 0 auto;
    max-height: 6rem;
  }
}
</style>
