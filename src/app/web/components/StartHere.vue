<script setup lang="ts">
import { computed } from 'vue'

// What is in the place of the editor while no file is open.
const props = defineProps<{
  hasFiles: boolean
  /** Whether the project is only for looking at. */
  isViewOnly: boolean
  /** Whether nobody knows what files there are, for want of a connection. */
  isOutOfReach: boolean
}>()

const emit = defineEmits<{ create: []; openExample: []; upload: [] }>()

const isNew = computed(() => !props.hasFiles && !props.isViewOnly && !props.isOutOfReach)

const hint = computed(() => {
  if (props.isOutOfReach) return 'The server cannot be reached, and so neither can your files.'
  if (props.isViewOnly) {
    return props.hasFiles ? 'Open one from the list of files.' : 'This project has no files yet.'
  }
  return props.hasFiles
    ? 'Open one from the list of files, or start another.'
    : 'Write one, and see what it makes, such as pictures and music.'
})
</script>

<template>
  <div class="start">
    <h2 class="start-title">{{ isNew ? 'Start with a program' : 'No file is open' }}</h2>
    <p class="start-hint">{{ hint }}</p>
    <div v-if="!isViewOnly && !isOutOfReach" class="start-choices">
      <button type="button" class="modal-button modal-button--primary" @click="emit('create')">
        New Program…
      </button>
      <button type="button" class="modal-button" @click="emit('openExample')">
        Open an Example
      </button>
      <button type="button" class="modal-button" @click="emit('upload')">Upload a File…</button>
    </div>
  </div>
</template>

<style scoped src="../../shared/dialog.css"></style>

<style scoped>
/* Over the editor, which stays on the page for the rest of the IDE. */
.start {
  position: absolute;
  inset: 0;
  padding: 3rem var(--space-lg) var(--space-lg);
  overflow: auto;
  background: var(--surface);
  color: var(--fg);
  text-align: center;
}

.start-title {
  margin: 0;
  font-size: 1.25rem;
}

.start-hint {
  max-width: 24rem;
  margin: 0.5rem auto 1.5rem;
  line-height: 1.5;
}

.start-choices {
  display: flex;
  flex-wrap: wrap;
  justify-content: center;
  gap: 0.5rem;
}
</style>
