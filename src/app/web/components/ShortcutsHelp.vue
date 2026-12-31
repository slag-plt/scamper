<script setup lang="ts">
import { computed, onMounted, onUnmounted, ref } from 'vue'
import { isMac, mod } from '../edit-commands'
import { vimBindings } from '../editor-prefs'
import { shortcutsHelpOpen as open } from '../shortcuts-help'

// A (?) button that reveals a cheat-sheet of the editor's keyboard shortcuts.
// The Help menu opens the same panel, hence the shared `open` above.
const root = ref<HTMLElement | null>(null)
const button = ref<HTMLButtonElement | null>(null)

// A few bindings differ per platform beyond the "Mod" key itself.
const foldPrefix = isMac ? ['Cmd', 'Alt'] : ['Ctrl', 'Shift']

// Neither suggestion appears on its own unless the Edit menu says so (#449),
// so both chords are the way to ask for one. Ctrl+Space is macOS's
// input-source switcher and is usually swallowed before the page ever sees it,
// hence the caveat there rather than an outright promise.
const suggestNote = 'or automatic from the Edit menu'
const autocompleteNote = isMac
  ? `if macOS lets it through, ${suggestNote}`
  : suggestNote

// The REPL's prompt has the file editor's keys for its layout too (#457).
const promptNote = 'or the REPL prompt'

interface Shortcut {
  label: string
  keys?: string[]
  note?: string
}
interface Group {
  title: string
  items: Shortcut[]
}

const groups = computed((): Group[] => [
  {
    title: 'Code',
    items: [
      { label: 'Autocomplete', keys: ['Ctrl', 'Space'], note: autocompleteNote },
      {
        label: 'Signature help',
        keys: [mod, 'Shift', 'Space'],
        note: suggestNote,
      },
      { label: 'Go to definition', keys: ['Alt', '.'] },
      { label: 'Find references', keys: ['Shift', 'Alt', '.'] },
      { label: 'Documentation', note: 'hover a name' },
    ],
  },
  {
    title: 'Edit',
    items: [
      { label: 'Reindent file', keys: ['Ctrl', 'I'], note: promptNote },
      { label: 'Reindent selection', keys: ['Tab'] },
      { label: 'Outdent', keys: ['Shift', 'Tab'] },
      {
        label: 'Leave the editor',
        keys: ['Esc'],
        // Vim takes the first one, to go back to its normal mode.
        note: vimBindings.value ? 'twice, then Tab' : 'then Tab',
      },
      {
        label: 'Tab moves on, or indents',
        keys: isMac ? ['Shift', 'Alt', 'M'] : ['Ctrl', 'M'],
      },
      { label: 'Reformat file', keys: [mod, 'Shift', 'I'], note: promptNote },
      { label: 'Toggle comment', keys: [mod, '/'] },
      { label: 'Add comment', keys: [mod, ';'] },
      { label: 'Remove comment', keys: [mod, 'Shift', ';'] },
      { label: 'Undo', keys: [mod, 'Z'] },
      { label: 'Redo', keys: [mod, 'Shift', 'Z'] },
    ],
  },
  {
    title: 'Find & run',
    items: [
      { label: 'Find in file', keys: [mod, 'F'] },
      // One line each, because these are two different commands on two
      // different chords: the pair above folds the block at the cursor, and
      // @codemirror/language binds fold-everything the same way everywhere.
      // The cheatsheet used to show only the first and label it "Fold /
      // unfold", which read as the View menu's Fold All under another name.
      { label: 'Fold / unfold block', keys: foldPrefix, note: '[ or ]' },
      { label: 'Fold / unfold all', keys: ['Ctrl', 'Alt'], note: '[ or ]' },
    ],
  },
  {
    title: 'File & run',
    items: [
      { label: 'Run program', keys: [mod, 'Enter'] },
      { label: 'Save now', keys: [mod, 'S'], note: 'autosaves anyway' },
      { label: 'Preferences', keys: [mod, ','] },
    ],
  },
])

function onDocMouseDown(e: MouseEvent) {
  if (open.value && root.value && !root.value.contains(e.target as Node)) {
    open.value = false
  }
}

function onKeyDown(e: KeyboardEvent) {
  if (open.value && e.key === 'Escape') {
    // Otherwise the focus would go with the panel.
    if (root.value?.contains(document.activeElement)) button.value?.focus()
    open.value = false
  }
}

onMounted(() => {
  document.addEventListener('mousedown', onDocMouseDown)
  document.addEventListener('keydown', onKeyDown)
})
onUnmounted(() => {
  document.removeEventListener('mousedown', onDocMouseDown)
  document.removeEventListener('keydown', onKeyDown)
})
</script>

<template>
  <span ref="root" class="shortcuts-help">
    <button
      ref="button"
      type="button"
      class="icon-button fa-solid fa-circle-question"
      aria-label="Keyboard shortcuts"
      aria-haspopup="dialog"
      :aria-expanded="open"
      @click="open = !open"
    ></button>
    <!-- Takes the focus so that the arrow keys can scroll it. -->
    <div v-if="open" class="panel" role="dialog" aria-label="Keyboard shortcuts" tabindex="0">
      <div class="panel-title">Keyboard shortcuts</div>
      <div v-for="group in groups" :key="group.title" class="group">
        <div class="group-title">{{ group.title }}</div>
        <div v-for="item in group.items" :key="item.label" class="row">
          <span class="label">{{ item.label }}</span>
          <span class="keys">
            <template v-for="(k, i) in item.keys ?? []" :key="i">
              <kbd>{{ k }}</kbd
              ><span v-if="i < (item.keys?.length ?? 0) - 1" class="plus">+</span>
            </template>
            <span v-if="item.note" class="note">{{ item.note }}</span>
          </span>
        </div>
      </div>
    </div>
  </span>
</template>

<style scoped>
.shortcuts-help {
  position: relative;
  display: inline-flex;
}

.panel {
  position: absolute;
  top: calc(100% + 6px);
  right: 0;
  z-index: var(--z-popover);
  min-width: 250px;
  max-width: 320px;
  /* Below the toolbar, on a screen too low for all of it. */
  max-height: calc(100vh - 6rem);
  overflow-y: auto;
  padding: 0.6em 0.75em 0.75em;
  background: var(--surface);
  color: var(--fg);
  border: 1px solid var(--border);
  border-radius: var(--radius-lg);
  box-shadow: var(--shadow-lg);
  font-size: 0.85rem;
  text-align: left;
  cursor: default;
}

.panel-title {
  font-weight: 600;
  margin-bottom: 0.25em;
}

.group-title {
  margin: 0.55em 0 0.15em;
  font-size: 0.68rem;
  text-transform: uppercase;
  letter-spacing: 0.05em;
  opacity: 0.55;
}

.row {
  display: flex;
  justify-content: space-between;
  align-items: baseline;
  gap: 1em;
  padding: 0.12em 0;
}

.label {
  white-space: nowrap;
}

.keys {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: flex-end;
  gap: 0.2em;
}

kbd {
  padding: 0.05em 0.4em;
  font-family: inherit;
  font-size: 0.75rem;
  background: var(--surface-muted);
  border: 1px solid var(--border);
  border-radius: var(--radius-sm);
  white-space: nowrap;
}

.plus {
  font-size: 0.7rem;
  opacity: 0.5;
}

.note {
  font-size: 0.75rem;
  font-style: italic;
  opacity: 0.6;
}
</style>
