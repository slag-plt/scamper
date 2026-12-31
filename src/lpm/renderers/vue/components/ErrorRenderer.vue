<script setup lang="ts">
import { computed, inject, onUnmounted, ref } from 'vue'
import { namedMessage } from '../../../named-message'
import type { Range } from '../../../range'
import { ErrorLocatorKey } from '../error-locator'

/**
 * An error, laid out rather than flattened.
 *
 * `ScamperError.toString()` produces one line that opens with machinery --
 * `Runtime error [7:1-7:12]: (error) ...` -- so the first thing a student reads
 * is a phase name and a coordinate range, and the sentence telling them what is
 * actually wrong comes last. Here the message leads, and the call it happened
 * in and the rest follow on muted lines of their own.
 *
 * Where there is an ErrorLocator, pointing at an error marks the code it is
 * about, and a click goes there. The place is a button too, for the keyboard.
 *
 * The parts are read structurally rather than by importing ScamperError: this
 * is a presentational component, and pulling the LPM's error module into the
 * renderer graph gave the module loader a cycle to trip over. Anything without
 * those fields -- a plain Error escaping the runtime -- still renders, just
 * without the muted lines.
 */
interface ErrorParts {
  phase?: unknown
  modName?: unknown
  source?: unknown
  calls?: unknown
  range?: { begin?: { line?: unknown; col?: unknown } }
}

const props = defineProps<{ value: Error }>()

const parts = computed<ErrorParts>(() => props.value as Error & ErrorParts)

const str = (v: unknown): string | null =>
  typeof v === 'string' && v.length > 0 ? v : null

/** Whether this says that someone stopped the run, which is no error. */
const isStop = computed(() => parts.value.phase === 'Stopped')

/** The problem itself, which is what the reader needs first. */
const message = computed(() =>
  namedMessage({ message: props.value.message, source: parts.value.source }),
)

/** The call the error happened in, and the one that led to it. */
const calls = computed(() => str(parts.value.calls))

/**
 * Where it happened, in words rather than in `[line:col-line:col]`.
 *
 * Only the start: the end of the range is machinery, and the beginning is the
 * only part of it anyone navigates to. A line of -1 is the LPM's "no location".
 *
 * The file leads when the error is not in the open document -- an imported one
 * (#557). Its coordinates are offsets into *that* file, so a student told only
 * the line would go looking in the wrong one.
 */
const where = computed(() => {
  const file = str(parts.value.modName)
  const begin = parts.value.range?.begin
  const line = begin?.line
  const col = begin?.col
  if (typeof line !== 'number' || line < 0) {
    return file === null ? null : `in ${file}`
  }
  const at =
    typeof col === 'number' && col >= 0 && !isStop.value
      ? `line ${String(line)}, column ${String(col)}`
      : `line ${String(line)}`
  return file === null ? at : `in ${file}, ${at}`
})

/** What kind of error it is. */
const kind = computed(() => {
  const phase = str(parts.value.phase)
  return phase === null || isStop.value ? null : `${phase} error`
})

const locator = inject(ErrorLocatorKey, null)

/** The code the error is about, where a locator can still show it. */
const code = computed<Range | null>(() => {
  const { range, modName } = parts.value
  const line = range?.begin?.line
  const isInProgram =
    typeof line === 'number' && line >= 0 && str(modName) === null
  return isInProgram && locator?.isCurrent.value === true
    ? (range as Range)
    : null
})

const isMarked = ref(false)

function mark() {
  if (code.value === null) return
  isMarked.value = true
  locator?.mark(code.value)
}

function unmark() {
  if (!isMarked.value) return
  isMarked.value = false
  locator?.mark(null)
}

// The output can go away under the pointer, when the program runs again.
onUnmounted(unmark)

const rootEl = ref<HTMLElement | null>(null)

function goToCode(e: MouseEvent) {
  // A drag that selected some of the message, to copy it, ends in a click too.
  // The button leaves a selection as it is, so there it says nothing.
  const isOnButton = (e.target as Element).closest('button') !== null
  const selection = window.getSelection()
  const isSelecting =
    !isOnButton &&
    selection?.isCollapsed === false &&
    rootEl.value?.contains(selection.anchorNode) === true
  if (code.value !== null && !isSelecting) locator?.goTo(code.value)
}
</script>

<template>
  <!-- The button is the keyboard's way to do what a click anywhere does. -->
  <!-- eslint-disable-next-line vuejs-accessibility/click-events-have-key-events, vuejs-accessibility/no-static-element-interactions -->
  <div
    ref="rootEl"
    class="error"
    :class="{ 'has-code': code !== null, 'is-stop': isStop }"
    tabindex="0"
    @mouseenter="mark"
    @mouseleave="unmark"
    @focusin="mark"
    @focusout="unmark"
    @click="goToCode"
  >
    <span class="error-mark" aria-hidden="true">{{ isStop ? '■' : '⚠' }}</span>
    <div class="error-body">
      <strong class="error-message">{{ message }}</strong>
      <span v-if="calls !== null" class="error-calls">{{ calls }}</span>
      <!-- The place carries the file, so that the two read as one place ("in
           m.scm, line 4, column 3") rather than as two facts. -->
      <span v-if="kind !== null || where !== null" class="error-origin">
        {{ kind }}<template v-if="kind !== null && where !== null"> · </template>
        <button v-if="code !== null" type="button" class="error-place" title="Go to this code">{{ where }}</button>
        <template v-else>{{ where }}</template>
      </span>
    </div>
  </div>
</template>

<style scoped>
/*
 * --danger is the palette's one red, and it is tuned to clear AA as text in
 * both themes. (There used to be a second, --error-accent, whose light value
 * was a pale background tint reading ~1.8:1 as text; it is gone.)
 */
.error {
  display: flex;
  align-items: flex-start;
  gap: var(--space-md);
  padding: var(--space-md) var(--space-lg);
  background: var(--test-error-bg);
  border-left: 3px solid var(--danger);
  border-radius: var(--radius-sm);
  color: var(--fg);
}

.error-mark {
  flex-shrink: 0;
  color: var(--danger);
  font-size: var(--text-base);
  line-height: var(--leading-tight);
}

.error-body {
  display: flex;
  flex-direction: column;
  gap: var(--space-2xs);
  min-width: 0;
}

.error-message {
  font-weight: 600;
  line-height: var(--leading-tight);
  /* Errors are prose, so let them wrap like prose even inside the output
     pane's pre-wrap. */
  white-space: normal;
}

.error.has-code {
  cursor: pointer;
}

.error-place {
  padding: 0;
  border: none;
  background: none;
  font: inherit;
  color: inherit;
  text-decoration: underline;
  cursor: pointer;
}

/* One line, in grey. */
.error.is-stop {
  align-items: baseline;
  background: none;
  border-left-color: var(--test-border);
}

.is-stop .error-mark {
  color: inherit;
  font-size: var(--text-xs);
  opacity: 0.7;
}

.is-stop .error-body {
  flex-direction: row;
  flex-wrap: wrap;
  align-items: baseline;
  column-gap: 1ch;
}

.is-stop .error-calls + .error-origin::before {
  content: '· ';
}

.is-stop .error-message {
  font-weight: 400;
  opacity: 0.8;
}

.error-calls,
.error-origin {
  font-family: var(--font-mono);
  font-size: var(--text-xs);
  color: var(--fg);
  opacity: 0.7;
  white-space: normal;
}
</style>
