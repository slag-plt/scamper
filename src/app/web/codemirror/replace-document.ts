import { isolateHistory } from '@codemirror/commands'
import type { EditorView } from '@codemirror/view'
import { editsBetween, normalise } from '../../../live/text'

/**
 * Turns the document into `contents` by an ordinary edit: one that can be undone, on
 * its own, and that leaves the cursor where it was in the text.
 */
export function replaceDocument(view: EditorView, contents: string): void {
  const edits = editsBetween(view.state.doc.toString(), normalise(contents))
  if (edits.length === 0) return

  const changes = view.state.changes(edits)
  const { anchor, head } = view.state.selection.main
  view.dispatch({
    changes,
    selection: { anchor: changes.mapPos(anchor, 1), head: changes.mapPos(head, 1) },
    scrollIntoView: true,
    // Or undoing it would undo what was typed just before as well.
    annotations: isolateHistory.of('full'),
  })
}
