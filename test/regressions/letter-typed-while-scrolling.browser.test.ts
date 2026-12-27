import { EditorView } from '@codemirror/view'
import { afterEach, beforeEach, expect, test } from 'vitest'
import * as Y from 'yjs'

import { mkFreshEditorState } from '../../src/app/web/codemirror/codemirror'
import { modeFor } from '../../src/app/web/codemirror/modes'
import { textIn } from '../../src/live/text'

// #916: a letter typed at the end of a line wider than the editor scrolls it. Chromium
// may say so before it says that the text has changed, and CodeMirror then took the
// letter with the cursor of before, so that the next one went in front of it.
// jsdom has no IntersectionObserver, without which CodeMirror ignores scrolling.

const LINE = 'wide '.repeat(40)

let view: EditorView

beforeEach(async () => {
  const text = textIn(new Y.Doc())
  text.insert(0, LINE)
  view = new EditorView({
    state: mkFreshEditorState(text, {
      dirtyAction: () => undefined,
      isReadOnly: false,
      mode: modeFor('wide.txt'),
    }),
    parent: document.body,
  })
  view.dom.style.width = '300px'
  view.focus()
  view.dispatch({ selection: { anchor: LINE.length }, scrollIntoView: true })
  // It ignores scrolling until it is told that it is on screen, which is in the same frame.
  await new Promise((resolve) => { new IntersectionObserver(resolve).observe(view.contentDOM) })
  await new Promise(requestAnimationFrame)
})

afterEach(() => { view.destroy() })

/** Does what Chromium does for a key, with the news of it in the unlucky order. */
async function type(letter: string) {
  const selection = getSelection()
  const node = selection?.focusNode
  if (!selection || !(node instanceof Text)) throw new Error('The cursor is not in the text')
  const at = selection.focusOffset
  node.insertData(at, letter)
  selection.collapse(node, at + letter.length)
  const { length } = view.state.doc
  view.scrollDOM.dispatchEvent(new Event('scroll'))
  expect(view.state.doc.length, 'the editor should read the letter at the scroll').toBe(length + 1)
  // Lets the editor be told of the change as well.
  await Promise.resolve()
}

test('letters stay in order when the editor scrolls as they are typed', async () => {
  for (const letter of 'abc') await type(letter)
  expect(view.state.doc.toString()).toBe(`${LINE}abc`)
  expect(view.state.selection.main.head).toBe(LINE.length + 3)
})
