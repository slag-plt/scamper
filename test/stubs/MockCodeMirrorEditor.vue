<script setup lang="ts">
import { onMounted, onUnmounted, ref } from 'vue'
import type * as Y from 'yjs'
import { useEditorRegistration } from '../../src/app/web/composables/editor-context'
import { makeMockCodeMirrorEditorAdapter } from './mock-code-mirror-editor-adapter'
import { mockEditorHandle } from './mock-editor-handle'
import type { CursorStatus } from '../../src/app/web/codemirror/enclosing-form'
import { fileKindOf } from '../../src/fs/fs'
import { mkLoc } from '../../src/lpm'
import { editTo } from '../../src/live/text'

const props = defineProps<{
  filename?: string | null
  binaryFile?: { name: string; url: string | null } | null
}>()

const emit = defineEmits<{
  dirty: [isFromElsewhere: boolean]
  cursorChange: [status: CursorStatus]
}>()

/** Reports where the cursor is, as the real editor does on every load and move. */
function reportCursor() {
  emit('cursorChange', {
    line: 1,
    column: 1,
    path: [...mockEditorHandle.cursorPath],
    statement: mockEditorHandle.cursorPath.length > 0 ? mkLoc(1, 0, 0) : null,
  })
}

const editorRegistration = useEditorRegistration()
const src = ref('')
// The open file's text, which the real editor is bound to.
let open: Y.Text | null = null

/** Shows what is in it now, whoever changed that. */
const showChange = (_: Y.YTextEvent, { local }: Y.Transaction) => {
  src.value = open?.toString() ?? ''
  emit('dirty', !local)
}

/** Binds to another text, or to none. */
function bindTo(text: Y.Text | null) {
  open?.unobserve(showChange)
  open = text
  open?.observe(showChange)
}

const loaded = ref(false)
const readOnly = ref(false)
const isScamper = ref(true)

const adapter = makeMockCodeMirrorEditorAdapter(
  {
    getDoc() {
      return src.value
    },
    isLoaded() {
      return loaded.value
    },
    openDocument(
      text: Y.Text,
      opts: { readOnly?: boolean; filename?: string } = {},
    ) {
      loaded.value = true
      bindTo(text)
      src.value = text.toString()
      readOnly.value = opts.readOnly ?? false
      // The real adapter derives this from the name (#385), and the menu tests
      // grey items off it, so the stub keeps the tie rather than hardcoding it.
      isScamper.value =
        opts.filename === undefined || fileKindOf(opts.filename) === 'scamper'
      reportCursor()
    },
    initializeDummyDoc() {
      loaded.value = false
      bindTo(null)
      src.value = ''
      isScamper.value = true
    },
    replaceDoc(nextSrc: string) {
      // The real adapter applies this as an undoable edit; for the stub the
      // observable part is that the document changed and the file is dirty.
      if (open !== null) editTo(open, nextSrc)
    },
    setExampleMarks(outcomes) {
      mockEditorHandle.exampleMarks = [...outcomes]
    },
    selectRange(from: number, to: number) {
      mockEditorHandle.selection = { from, to }
    },
    getQueriedRange: () => mockEditorHandle.highlighted,
    markQueried(range) {
      mockEditorHandle.queried = range
    },
    status: () => ({
      // The real editor's no-file state is read-only, and the menus grey
      // themselves out from this, so the stub keeps that tie. An internal file
      // opened for looking at is read-only too (#178).
      readOnly: !loaded.value || readOnly.value,
      hasSelection: false,
      canUndo: false,
      canRedo: false,
      onIdentifier: false,
      isScamper: isScamper.value,
    }),
  },
  { calls: mockEditorHandle.commands },
)

onMounted(() => {
  editorRegistration.register(adapter)
  mockEditorHandle.adapter = adapter
  mockEditorHandle.commands.length = 0
  mockEditorHandle.exampleMarks = []
  mockEditorHandle.selection = null
  mockEditorHandle.queried = null
  reportCursor()
})

onUnmounted(() => {
  bindTo(null)
  editorRegistration.unregister(adapter)
  if (mockEditorHandle.adapter === adapter) {
    mockEditorHandle.adapter = null
  }
})

function onInput(event: Event): void {
  const { value } = event.target as HTMLTextAreaElement
  if (open !== null) {
    editTo(open, value)
    return
  }
  src.value = value
  emit('dirty', false)
}
</script>

<template>
  <textarea aria-label="Source code" :value="src" @input="onInput" />
  <!--
    Mirrors the real component's overlay for a binary file (#385), so an IDE
    test can see that one is being shown without mounting CodeMirror itself.
  -->
  <div v-if="props.binaryFile" role="note">
    <img
      v-if="props.binaryFile.url"
      :src="props.binaryFile.url"
      :alt="props.binaryFile.name"
    />
    <p v-else>
      {{ props.binaryFile.name }} is a binary file and can't be opened in the
      editor.
    </p>
  </div>
</template>
