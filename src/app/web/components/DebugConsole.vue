<script setup lang="ts">
import type { DebugEntry } from '../composables/use-debug-console'

/** The Debug Console's contents: the values that a program probed, as text. */
defineProps<{ entries: readonly DebugEntry[] }>()
</script>

<template>
  <!-- A log, so that a screen reader reads out each entry as it arrives. -->
  <div class="debug-console" role="log" aria-label="Debug console" tabindex="0">
    <div class="debug-entries">
      <p v-if="entries.length === 0" class="debug-note">
        Nothing yet. Wrap part of your program in (probe ...) to see its value here.
      </p>
      <div v-for="entry in entries" :key="entry.id" class="debug-entry">
        {{ entry.text }}
      </div>
    </div>
  </div>
</template>

<style scoped>
/* Reversed, a column is scrolled to its end to begin with and stays there as
   entries arrive, unless someone has scrolled back to read. */
.debug-console {
  flex: 1;
  min-height: 0;
  overflow: auto;
  display: flex;
  flex-direction: column-reverse;
}

.debug-entries {
  /* At the top while there are only a few. */
  margin-bottom: auto;
  padding: var(--space-md) var(--space-lg);
  font-family: var(--font-mono);
}

/* The lines after an entry's first are indented, to tell them from the next. */
.debug-entry {
  padding-left: 2ch;
  text-indent: -2ch;
  white-space: pre-wrap;
  overflow-wrap: anywhere;
}

.debug-note {
  margin: 0;
  font-family: var(--font-sans);
  font-style: italic;
}
</style>
