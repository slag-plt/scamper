// Ties an editor to the text of a shared document (src/live/text.ts), so that
// each shows what is typed into the other.

import {
  EditorState,
  Transaction,
  type ChangeSpec,
  type Extension,
} from '@codemirror/state'
import { yCollab, ySyncAnnotation } from 'y-codemirror.next'
import type { Awareness } from 'y-protocols/awareness'
import type * as Y from 'yjs'
import { isHighHalf, isLowHalf, normalise } from '../../../live/text'

/** @returns true iff `tr` shows an edit made elsewhere, not one made here */
export function isFromElsewhere(tr: Transaction): boolean {
  return tr.annotation(ySyncAnnotation) !== undefined
}

/**
 * Makes each edit one of whole characters. An emoji is two units long, and Vim
 * for one can go between them and delete half of it. Yjs cannot hold the other
 * half, so without this the editor and the document would differ from then on.
 */
const editsWholeCharacters = EditorState.transactionFilter.of((tr) => {
  if (!tr.docChanged || isFromElsewhere(tr)) return tr
  const { newDoc } = tr
  const changes: ChangeSpec[] = []
  tr.changes.iterChangedRanges((_fromA, _toA, from, to) => {
    const cutsBefore = from > 0 && isHighHalf(newDoc.sliceString(from - 1, from))
    const cutsAfter = isLowHalf(newDoc.sliceString(to, to + 1))
    const start = cutsBefore ? from - 1 : from
    const end = cutsAfter ? to + 1 : to
    const text = newDoc.sliceString(start, end)
    const insert = normalise(text)
    if (cutsBefore || cutsAfter || insert !== text) {
      changes.push({ from: start, to: end, insert })
    }
  })
  if (changes.length === 0) return tr
  // Each half makes way for one unit, so every position stays what it was.
  return [tr, { changes, selection: tr.newSelection, sequential: true }]
})

/**
 * The editor of `text`, whose state has to be made with what `text` holds. It shows
 * where others are in the text if there is an `awareness`.
 *
 * Undo stays CodeMirror's own, rather than the one that comes with the binding:
 * it takes back one's own edits only, once it is told which those are.
 */
export function boundTo(text: Y.Text, awareness: Awareness | null = null): Extension {
  return [
    yCollab(text, awareness, { undoManager: false }),
    editsWholeCharacters,
    EditorState.transactionExtender.of((tr) =>
      isFromElsewhere(tr)
        ? { annotations: Transaction.addToHistory.of(false) }
        : null,
    ),
  ]
}

/**
 * An editor for looking only. CodeMirror leaves it to each command to respect
 * `readOnly`, so this drops the edits of any that does not.
 */
export const viewOnly: Extension = [
  EditorState.readOnly.of(true),
  EditorState.changeFilter.of(isFromElsewhere),
]
