<script setup lang="ts">
import { nextTick, onMounted, onUnmounted, ref, watch } from 'vue'
import CellEditor from './CellEditor.vue'
import ColumnRuler from '../../../scheme/ast-components/ColumnRuler.vue'
import FormattedValue from '../../../scheme/ast-components/FormattedValue.vue'
import PopupMenu from './PopupMenu.vue'
import { provideColumns } from '../composables/use-columns'
import { provideRenderOptions } from '../composables/use-render-options'
import { canStepEntry, type ReplEntry } from '../composables/use-repl'
import type { CellEditorHandle } from '../codemirror/cell-editor'
import { transcriptText } from '../repl-transcript'
import type { MenuItem } from '../menu'

/**
 * The REPL: a transcript of what has been tried, and a prompt to try the next
 * thing (#399).
 *
 * Reads as the file continued, but nothing here touches the file. What it is
 * working from is said once, in the banner, rather than repeated beside every
 * entry.
 */
const props = defineProps<{
  entries: ReplEntry[]
  /** What the session was seeded from. */
  banner: string
  /** True while an entry is running: the prompt waits and Stop appears. */
  isBusy: boolean
  /** True once the file has been edited since this session was seeded. */
  isStale?: boolean
  /**
   * True while a trace is being collected, which takes a moment on a long
   * statement. Only one at a time, so the offer is withdrawn rather than left
   * to be clicked and do nothing -- as the Step in the menu bar is.
   */
  isStepping?: boolean
  /**
   * The program the prompt continues -- the file and the entries so far -- for
   * the language server to analyse it inside.
   */
  context?: string
  /** The folder that the file is in. */
  folder?: string
  /** The commands typed so far, oldest first, for Up and Down to walk. */
  history?: string[]
}>()

const emit = defineEmits<{
  submit: [text: string]
  interrupt: []
  restart: []
  /** Step through an entry that has already run (#424). */
  step: [entry: ReplEntry]
}>()

provideRenderOptions()
const setColumns = provideColumns()

/**
 * The document the prompt is, as far as the language server is concerned.
 *
 * One window, so one URI: it is opened when the window mounts and closed when
 * it goes, and a second window would need a second one.
 */
const PROMPT_URI = 'inmemory://repl-prompt.scm'

const scrollEl = ref<HTMLDivElement | null>(null)
const promptRef = ref<CellEditorHandle | null>(null)

/**
 * Where the caret is in the history: an index into `history`, or null when the
 * prompt holds something typed rather than something recalled.
 */
const recalled = ref<number | null>(null)

/**
 * The right-click menu on an entry, or null when none is up (#424).
 *
 * The same offer as the button beside the entry, for someone who reaches for a
 * context menu rather than hunting for a control that only appears on hover.
 */
const menu = ref<{ x: number; y: number; items: MenuItem[] } | null>(null)

function onEntryContextMenu(event: MouseEvent, entry: ReplEntry) {
  // Nothing of ours to offer, so the browser's own menu is left alone: taking
  // it away would cost the reader Copy and give nothing back.
  if (!canStepEntry(entry)) return
  event.preventDefault()
  menu.value = {
    x: event.clientX,
    y: event.clientY,
    items: [
      {
        label: 'Step through this',
        // Shown greyed rather than withheld while another trace collects, so
        // the menu does not change shape depending on when it is opened.
        disabled: props.isStepping,
        run: () => {
          emit('step', entry)
        },
      },
    ],
  }
}

function onSubmit(text: string) {
  if (props.isBusy) return
  promptRef.value?.clear()
  recalled.value = null
  emit('submit', text)
}

/**
 * Up and down at the edges of the prompt walk what has already been typed, as
 * every terminal does. The list walked is the history rather than the
 * transcript, so a restart does not take it away and nothing in it is anything
 * but text someone typed.
 */
function onHistory(direction: -1 | 1, handled: { value: boolean }) {
  const typed = props.history ?? []
  if (typed.length === 0) return
  const at = recalled.value ?? typed.length
  const to = Math.min(typed.length, Math.max(0, at + direction))
  if (to === at) return
  handled.value = true
  recalled.value = to === typed.length ? null : to
  promptRef.value?.setText(to === typed.length ? '' : typed[to])
}

/** What the hint line says when it has nothing else to report. */
const DEFAULT_HINT = 'Enter runs the line; Shift+Enter adds another.'

const hint = ref(DEFAULT_HINT)
let hintTimer: ReturnType<typeof setTimeout> | undefined

/** Says `message` in the hint line, then puts the hint back. */
function flashHint(message: string) {
  hint.value = message
  clearTimeout(hintTimer)
  hintTimer = setTimeout(() => {
    hint.value = DEFAULT_HINT
  }, 2000)
}

/**
 * Puts the whole transcript on the clipboard (#459). Dragging across the
 * entries copies the same text; this is for when the transcript is longer than
 * a drag is worth.
 */
async function copyTranscript() {
  try {
    // Inside the try because `navigator.clipboard` is simply absent outside a
    // secure context -- and under jsdom -- however firmly the DOM types
    // promise it, and that is the same failure as the browser refusing.
    await navigator.clipboard.writeText(transcriptText(props.entries))
    flashHint('Copied.')
  } catch {
    flashHint('Could not copy.')
  }
}

onUnmounted(() => {
  clearTimeout(hintTimer)
})

// Opened deliberately, from a button or a menu, so the caret belongs in the
// prompt: a REPL that has to be clicked into before it can be typed in is a
// REPL with an extra step in front of every use.
onMounted(() => {
  promptRef.value?.focus()
})

// A transcript is read from the bottom: a new entry, and whatever it prints,
// should be what is on screen when it arrives.
watch(
  () => [props.entries.length, props.isBusy] as const,
  () => {
    void nextTick(() => {
      if (scrollEl.value !== null) {
        scrollEl.value.scrollTop = scrollEl.value.scrollHeight
      }
    })
  },
)

defineExpose({
  focusPrompt: () => {
    promptRef.value?.focus()
  },
})
</script>

<template>
  <!-- Contents only: the window chrome is PanelFrame's business, as it is for
       the trace window. -->
  <div class="repl-contents">
    <!-- Pinned above the transcript rather than written into it, as the output
         pane's warning is: the transcript scrolls, and a notice that scrolls
         away is a notice nobody reads. -->
    <p v-if="isStale" class="repl-stale" role="status">
      <i class="fa-solid fa-triangle-exclamation" aria-hidden="true"></i>
      <em>
        Warning: the file has changed since this REPL started. Restart to pick
        up the changes.
      </em>
    </p>
    <!-- A log, so a screen reader announces what an entry produced rather than
         leaving it to be hunted for. -->
    <div ref="scrollEl" class="repl-scroll" role="log">
      <p class="repl-banner">{{ banner }}</p>
      <ColumnRuler class="repl-ruler" @columns="setColumns" />

      <div v-for="entry in entries" :key="entry.id" class="repl-entry">
        <!-- The menu is offered over what was typed, not over what the entry
             produced: output holds pictures and players of its own, whose
             right-click menus are the browser's to give. -->
        <div
          v-if="entry.source.length > 0"
          class="repl-source"
          @contextmenu="onEntryContextMenu($event, entry)"
        >
          <span class="repl-marker" aria-hidden="true">&gt;</span>
          <CellEditor :source="entry.source" is-read-only />
          <!-- Out of the way until it is wanted: shown on hover, and on focus
               so it can be reached by keyboard rather than by pointer alone. -->
          <button
            v-if="canStepEntry(entry)"
            type="button"
            class="repl-step fa-solid fa-shoe-prints"
            title="Step through this"
            aria-label="Step through this"
            :disabled="isStepping"
            @click="emit('step', entry)"
          ></button>
        </div>
        <div
          v-for="(value, i) in entry.values"
          :key="i"
          class="repl-value"
        >
          <FormattedValue :value="value" :program="entry.programs[i]" />
        </div>
      </div>

      <div class="repl-entry repl-prompt">
        <span class="repl-marker" aria-hidden="true">&gt;</span>
        <!-- The prompt is the only cell the language server holds: the entries
             above it are a record, and one document each would be a document
             per line ever typed. -->
        <CellEditor
          ref="promptRef"
          :lsp-uri="PROMPT_URI"
          :context="context"
          :folder="folder"
          @submit="onSubmit"
          @history="onHistory"
        />
      </div>
    </div>

    <div class="repl-controls">
      <!-- Also where Copy reports itself, so what it did is announced rather
           than left to be noticed. -->
      <span class="repl-hint" aria-live="polite">{{ hint }}</span>
      <!-- Left of Stop, which comes and goes, so Copy never moves under the
           pointer. -->
      <button
        type="button"
        class="repl-button"
        title="Copy the whole transcript"
        :disabled="entries.length === 0"
        @click="() => void copyTranscript()"
      >
        <i class="fa-solid fa-copy" aria-hidden="true"></i> Copy
      </button>
      <button
        v-if="isBusy"
        type="button"
        class="repl-button"
        title="Stop the entry that is running"
        @click="emit('interrupt')"
      >
        <i class="fa-solid fa-stop" aria-hidden="true"></i> Stop
      </button>
      <button
        type="button"
        class="repl-button"
        title="Start again from the file as it is now"
        @click="emit('restart')"
      >
        <i class="fa-solid fa-rotate-right" aria-hidden="true"></i> Restart
      </button>
    </div>

    <PopupMenu
      v-if="menu !== null"
      :x="menu.x"
      :y="menu.y"
      :items="menu.items"
      @close="menu = null"
    />
  </div>
</template>

<style scoped>
.repl-contents {
  flex: 1;
  min-height: 0;
  display: flex;
  flex-direction: column;
}

/* The same strip the output pane uses for the same message, so the two read as
   one warning rather than two designs. */
.repl-stale {
  flex-shrink: 0;
  display: flex;
  align-items: baseline;
  gap: 0.4em;
  margin: 0;
  padding: 0.25em 0.5em;
  background: var(--surface-muted);
  border-bottom: 1px solid var(--border);
  font-size: 0.85em;
  color: var(--fg);
}

.repl-scroll {
  flex: 1;
  min-height: 0;
  overflow: auto;
  /* Room for a scroll bar at all times. If one could take it from the values as
     it appears, laying them out again could make it disappear, and so on. */
  scrollbar-gutter: stable;
  padding: 0.5em 0.6em;
}

.repl-banner {
  margin: 0 0 0.6em;
  font-size: 0.85em;
  font-style: italic;
  opacity: 0.75;
}

.repl-entry {
  margin-bottom: 0.35em;
}

/* The marker and the cell sit on one line, with the cell taking the rest of
   the width so a long entry wraps under itself rather than under the marker. */
.repl-source,
.repl-prompt {
  display: flex;
  align-items: flex-start;
  gap: 0.4em;
}

.repl-source > :deep(*),
.repl-prompt > :deep(*) {
  flex: 1;
  min-width: 0;
}

.repl-marker {
  flex: 0 0 auto;
  opacity: 0.5;
  font-family: var(--font-mono, monospace);
  user-select: none;
}

/* Beside the entry rather than stretched across it: the rule above gives every
   child of .repl-source a flex of 1, and this is the exception. */
.repl-source > .repl-step {
  flex: 0 0 auto;
  border: none;
  background: none;
  padding: 0.15em 0.35em;
  font-size: 0.85em;
  color: inherit;
  border-radius: 4px;
  cursor: pointer;
  /* Faded rather than removed, so it still holds its place in the layout and
     can be tabbed to -- focus below is what brings it back for the keyboard. */
  opacity: 0;
  transition: opacity 0.1s ease-in-out;
}

.repl-source:hover > .repl-step,
.repl-source > .repl-step:focus-visible {
  opacity: 0.75;
}

.repl-source > .repl-step:hover:not(:disabled),
.repl-source > .repl-step:focus-visible {
  opacity: 1;
  background: color-mix(in srgb, currentColor 20%, transparent);
}

.repl-source > .repl-step:disabled {
  cursor: default;
}

/* Nothing hovers on a touch screen, and a long press there is the browser's
   own gesture rather than a right-click -- so on one the button is the only
   way in, and hiding it until a hover that never comes would hide it for
   good. */
@media (hover: none) {
  .repl-source > .repl-step {
    opacity: 0.75;
  }
}

/* Output is indented under the entry that produced it, so the eye can follow
   the markers down the transcript. */
.repl-value {
  padding: 0.15em 0 0.15em 1.2em;
  white-space: pre-wrap;
}

/* As wide as a value. */
.repl-ruler {
  margin-left: 1.2em;
}

.repl-controls {
  flex-shrink: 0;
  display: flex;
  align-items: center;
  gap: 0.5em;
  border-top: 1px solid var(--border);
  background: var(--surface-muted);
  padding: 0.35em 0.5em;
}

.repl-hint {
  flex: 1;
  min-width: 0;
  font-size: 0.75em;
  opacity: 0.7;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.repl-button {
  flex-shrink: 0;
  border: none;
  background: none;
  padding: 0.3em 0.5em;
  font-size: 0.85em;
  color: inherit;
  border-radius: 4px;
  cursor: pointer;
}

.repl-button:hover:not(:disabled) {
  background: color-mix(in srgb, currentColor 20%, transparent);
}

.repl-button:disabled {
  opacity: 0.35;
  cursor: default;
}
</style>
