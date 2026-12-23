import {
  StateEffect,
  StateField,
  Transaction,
  type Extension,
} from '@codemirror/state'
import { Decoration, DecorationSet, EditorView } from '@codemirror/view'
import type { Range } from '../../../../lpm'

/** A mark that other panels put on one stretch of the code. */
export interface RangeMark {
  extension: Extension
  /** Moves the mark to `range`, or takes it away. */
  set: (view: EditorView, range: Range | null) => void
}

/**
 * Creates a mark drawn with the class `cls`. An edit takes it away, since what
 * put it there was about the code before the edit.
 */
export function mkRangeMark(cls: string): RangeMark {
  const setMark = StateEffect.define<Range | null>()
  const field = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(marks, tr) {
      if (tr.docChanged) return Decoration.none
      for (const e of tr.effects) {
        if (!e.is(setMark)) continue
        // A range's end is inclusive; a decoration's is not.
        const to = e.value === null ? 0 : e.value.end.idx + 1
        if (e.value === null || to > tr.state.doc.length) return Decoration.none
        return Decoration.set([
          Decoration.mark({ class: cls }).range(e.value.begin.idx, to),
        ])
      }
      return marks
    },
    provide: (f) => EditorView.decorations.from(f),
  })
  return {
    extension: field,
    set: (view, range) => {
      view.dispatch({
        effects: setMark.of(range),
        annotations: Transaction.addToHistory.of(false),
      })
    },
  }
}
