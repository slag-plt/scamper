<script setup lang="ts">
import { computed } from 'vue'
import type { Range } from '../../../lpm'
import {
  isPlaceable,
  messageOf,
  type ScamperDiagnostic,
} from '../../../scheme/diagnostic'
import { countProblems } from '../code-problems'
import { counted } from '../composables/use-run-announcer'

/**
 * What the compiler says about the open file, under its code. The bar is always there and
 * counts the problems, and a click on it shows or hides their list.
 */
const props = defineProps<{
  problems: readonly ScamperDiagnostic[]
  isOpen: boolean
}>()

defineEmits<{
  toggle: []
  /** A problem is being pointed at, about this code; null once it no longer is. */
  mark: [range: Range | null]
  /** A problem was clicked, about this code. */
  goTo: [range: Range]
}>()

const counts = computed(() => countProblems(props.problems))

const rows = computed(() => props.problems.map((d) => ({
  isError: d.severity === 'error',
  message: messageOf(d),
  range: isPlaceable(d) ? d.range : null,
})))
</script>

<template>
  <section class="code-problems" aria-label="Code Problems">
    <button
      type="button"
      class="bar"
      :aria-expanded="isOpen"
      :disabled="problems.length === 0"
      @click="$emit('toggle')"
    >
      <i
        class="fa-solid"
        :class="isOpen ? 'fa-caret-down' : 'fa-caret-right'"
        aria-hidden="true"
      ></i>
      <strong>Code Problems</strong>
      <span v-if="problems.length === 0" class="none">none</span>
      <span v-if="counts.errors > 0" class="error">
        <i class="fa-solid fa-circle-exclamation" aria-hidden="true"></i>
        {{ counted(counts.errors, 'error') }}
      </span>
      <span v-if="counts.warnings > 0" class="warning">
        <i class="fa-solid fa-triangle-exclamation" aria-hidden="true"></i>
        {{ counted(counts.warnings, 'warning') }}
      </span>
    </button>
    <ul v-if="isOpen">
      <li v-for="({ isError, message, range }, i) in rows" :key="i">
        <button
          type="button"
          class="problem"
          :disabled="range === null"
          @mouseenter="$emit('mark', range)"
          @mouseleave="$emit('mark', null)"
          @focus="$emit('mark', range)"
          @blur="$emit('mark', null)"
          @click="range && $emit('goTo', range)"
        >
          <i
            class="fa-solid"
            :class="isError ? 'fa-circle-exclamation error' : 'fa-triangle-exclamation warning'"
            role="img"
            :aria-label="isError ? 'Error' : 'Warning'"
          ></i>
          <span class="message">{{ message }}</span>
          <span v-if="range" class="line">line {{ range.begin.line }}</span>
        </button>
      </li>
    </ul>
  </section>
</template>

<style scoped>
.code-problems {
  --error: light-dark(oklch(50% 0.16 27), oklch(75% 0.13 27));
  --warning: light-dark(oklch(48% 0.1 75), oklch(80% 0.13 85));

  display: flex;
  flex-direction: column;
  flex-shrink: 0;
  /* The code keeps the larger part. */
  max-height: 40%;
  border-top: 1px solid var(--border);
  background: var(--surface-muted);
  color: var(--fg);
}

button {
  display: flex;
  align-items: baseline;
  gap: var(--space-md);
  width: 100%;
  border: none;
  background: none;
  color: inherit;
  font: inherit;
  font-size: var(--text-md);
  text-align: left;
}

button:not(:disabled) {
  cursor: pointer;
}

button:not(:disabled):hover {
  background: var(--surface-hover);
}

/* Inside, since the pane clips what is around it. */
button:focus-visible {
  outline: 2px solid var(--focus);
  outline-offset: -2px;
}

.bar {
  flex-shrink: 0;
  flex-wrap: wrap;
  row-gap: 0;
  padding: var(--space-xs) var(--space-lg);
  white-space: nowrap;
}

.bar > i {
  width: 0.7em;
}

.bar:disabled > i {
  visibility: hidden;
}

.bar > span {
  font-size: var(--text-sm);
}

.none {
  opacity: 0.75;
}

.error {
  color: var(--error);
}

.warning {
  color: var(--warning);
}

ul {
  min-height: 0;
  margin: 0;
  padding: 0 0 var(--space-xs);
  overflow-y: auto;
  list-style: none;
  background: var(--surface);
  border-top: 1px solid var(--border-muted);
}

.problem {
  padding: var(--space-sm) var(--space-lg);
}

.message {
  flex: 1;
  min-width: 0;
  overflow-wrap: anywhere;
  white-space: pre-line;
}

.line {
  flex-shrink: 0;
  color: var(--link);
  text-decoration: underline;
}
</style>
