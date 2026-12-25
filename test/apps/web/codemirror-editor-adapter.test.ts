import { EditorView } from '@codemirror/view'
import { expect, test, vi } from 'vitest'
import { ScamperLanguageServer } from '../../../src/app/web/codemirror/lsp/server'
import { createCodeMirrorEditorAdapter } from '../../../src/app/web/composables/codemirror-editor-adapter'
import { newText } from '../../../src/live/document'

// A file from Windows ends its lines with two characters. The editor has one, so
// comparing the two found a change at the end of every line, and made each of
// them two lines (#884).
test('replacing the document takes line breaks of any kind', () => {
  const editor = createCodeMirrorEditorAdapter(new EditorView(), () => undefined)
  editor.openDocument(newText('(display 1)\n(display 2)\n'), { filename: 'notes.txt' })

  editor.replaceDoc('(display 1)\r\n(display 22)\r\n')

  expect(editor.getDoc()).toBe('(display 1)\n(display 22)\n')
})

// Where the imports of the file are looked up (#570).
test('opening a file tells the language server its folder', () => {
  const setFolder = vi.spyOn(ScamperLanguageServer.prototype, 'setFolder')
  const editor = createCodeMirrorEditorAdapter(new EditorView(), () => undefined)
  editor.openDocument(newText(''), { filename: 'labs/lab1.scm' })
  expect(setFolder).toHaveBeenLastCalledWith('inmemory://main.scm', 'labs')
  editor.openDocument(newText(''), { filename: 'lab1.scm' })
  expect(setFolder).toHaveBeenLastCalledWith('inmemory://main.scm', '')
})
