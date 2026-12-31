<script setup lang="ts">
import { counted } from '../composables/use-run-announcer'
import {
  showSourceWithOutput,
  toggleShowSourceWithOutput,
} from '../output-prefs'

/**
 * The output window's own strip of controls.
 *
 * Only what is about how the output is *shown* lives here. Stepping used to,
 * back when a trace ran in place and had to be driven from beside it; it now
 * has its own window with its own controls, and the buttons here were left
 * pointing at a mode nothing starts any more.
 */
defineProps<{
  /** Whether to say that this is the output, which a tab or a title bar can do too. */
  hasTitle?: boolean
  /** What to say of the output, if it is not of the code as it is now. */
  note?: string
  /** How many errors there are in the output. */
  errors?: number
}>()

defineEmits<{ goToError: [] }>()
</script>

<template>
  <div class="results-toolbar">
    <div class="results-title">
      <span v-if="hasTitle">Output</span>
      <!-- Always here, also when the errors themselves are scrolled away. -->
      <button
        v-if="errors"
        type="button"
        class="errors"
        :title="errors === 1 ? 'Go to the error' : 'Go to the first error'"
        @click="$emit('goToError')"
      >
        <i class="fa-solid fa-circle-exclamation" aria-hidden="true"></i>
        {{ counted(errors, 'error') }}
      </button>
      <span v-if="note" class="note">{{ note }}</span>
    </div>
    <div>
      <button
        type="button"
        class="icon-button fa-solid fa-code"
        :class="{ active: showSourceWithOutput }"
        :title="
          showSourceWithOutput
            ? 'Hide the source of each result'
            : 'Show the source of each result'
        "
        aria-label="Show source with output"
        role="switch"
        :aria-checked="showSourceWithOutput"
        @click="toggleShowSourceWithOutput()"
      ></button>
    </div>
  </div>
</template>

<style scoped>
/* A strip, like the trace window's controls: it has to hold its height in the
   window's flex column and read as chrome rather than as the first result. */
.results-toolbar {
  flex-shrink: 0;
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 0.5em;
  padding: 0.25em 0.5em;
  background: var(--surface-muted);
  border-bottom: 1px solid var(--border);
}

.results-toolbar > div {
  display: flex;
  align-items: center;
  gap: 0.25em;
}

.results-title {
  min-width: 0;
  color: var(--fg);
  overflow: hidden;
  white-space: nowrap;
  /* As in the title bar of a window, and as Code Problems. */
  font-size: var(--text-md);
  font-weight: 600;
}

.results-toolbar > .results-title {
  gap: var(--space-md);
}

.errors {
  flex-shrink: 0;
  padding: 0 var(--space-xs);
  border: none;
  border-radius: var(--radius-sm);
  background: none;
  color: var(--error);
  font: inherit;
  font-size: var(--text-sm);
  font-weight: normal;
  cursor: pointer;
}

.errors:hover {
  background: var(--surface-hover);
}

.note {
  min-width: 0;
  font-size: var(--text-sm);
  font-weight: normal;
  overflow: hidden;
  text-overflow: ellipsis;
}

/* A toggle rather than a command, so it has to look pressed while it is on. */
.active {
  background: var(--accent);
  color: var(--accent-fg);
  border-radius: 3px;
}
</style>
