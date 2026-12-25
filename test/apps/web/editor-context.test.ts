import { shallowRef } from 'vue'
import { describe, expect, test } from 'vitest'
import { mkLoc } from '../../../src/lpm'
import type { CodeMirrorEditorAdapter } from '../../../src/app/web/composables/codemirror-editor-adapter'
import { makeMockCodeMirrorEditorAdapter } from '../../stubs/mock-code-mirror-editor-adapter'
import { newText } from '../../../src/live/document'

function createTestEditorContext() {
  const holder = shallowRef<CodeMirrorEditorAdapter | null>(null)
  return {
    editor: () => {
      if (!holder.value) {
        throw new Error('Editor is not ready')
      }
      return holder.value
    },
    register(adapter: CodeMirrorEditorAdapter) {
      holder.value = adapter
    },
    unregister(adapter: CodeMirrorEditorAdapter) {
      if (holder.value === adapter) {
        holder.value = null
      }
    },
  }
}

describe('editor context', () => {
  test('editor accessor throws before register', () => {
    const { editor } = createTestEditorContext()
    expect(() => editor()).toThrow('Editor is not ready')
  })

  test('editor accessor delegates to the registered adapter', () => {
    const ctx = createTestEditorContext()
    const adapter = makeMockCodeMirrorEditorAdapter({
      getDoc: () => 'hello',
      isLoaded: (): boolean => true,
      openDocument: (text) => {
        adapter.getDoc = () => text.toString()
      },
      initializeDummyDoc: () => {
        adapter.getDoc = () => ''
        adapter.isLoaded = () => false
      },
      getCursorLoc: () => mkLoc(1, 2, 3),
    })
    ctx.register(adapter)

    expect(ctx.editor().getDoc()).toBe('hello')
    ctx.editor().openDocument(newText('world'))
    expect(ctx.editor().getDoc()).toBe('world')
    ctx.editor().initializeDummyDoc()
    expect(ctx.editor().getDoc()).toBe('')
    expect(ctx.editor().getCursorLoc()).toEqual(mkLoc(1, 2, 3))

    ctx.unregister(adapter)
    expect(() => ctx.editor()).toThrow('Editor is not ready')
  })

  test('unregister only clears matching adapter', () => {
    const ctx = createTestEditorContext()
    const first = makeMockCodeMirrorEditorAdapter({
      getDoc: () => 'first',
      getCursorLoc: () => mkLoc(0, 0, 0),
    })
    const second = makeMockCodeMirrorEditorAdapter({
      getDoc: () => 'second',
      getCursorLoc: () => mkLoc(1, 1, 1),
    })

    ctx.register(first)
    ctx.register(second)
    ctx.unregister(first)

    expect(ctx.editor().getDoc()).toBe('second')
  })
})
