import { EditorView } from '@codemirror/view'
import { expect, test } from 'vitest'
import { createCodeMirrorEditorAdapter } from '../../../src/app/web/composables/codemirror-editor-adapter'

// A file from Windows ends its lines with two characters. The editor has one, so
// comparing the two found a change at the end of every line, and made each of
// them two lines (#884).
test('replacing the document takes line breaks of any kind', () => {
  const editor = createCodeMirrorEditorAdapter(new EditorView(), () => undefined)
  editor.initializeDoc('(display 1)\n(display 2)\n', { filename: 'notes.txt' })

  editor.replaceDoc('(display 1)\r\n(display 22)\r\n')

  expect(editor.getDoc()).toBe('(display 1)\n(display 22)\n')
})
