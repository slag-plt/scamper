import { StateEffect, StateField, Transaction } from '@codemirror/state'
import type { EditorState } from '@codemirror/state'
import { Decoration, DecorationSet, EditorView } from '@codemirror/view'
import { mkLoc, mkRange, type Range } from '../../../../lpm'
import { lineColumnAt } from '../enclosing-form'

/**
 * What the Values panel is asked about: the highlighted code, less any space
 * around it, or the code at the caret. A caret just past an expression means
 * that expression, as it does when an editor matches brackets.
 */
export function queriedRange(state: EditorState): Range {
  const { from, to } = state.selection.main
  const src = state.doc.toString()
  const isBlank = (i: number) => /\s/.test(src.charAt(i))
  let first = from
  let last = to - 1
  while (first < last && isBlank(first)) first++
  while (last > first && isBlank(last)) last--
  if (from === to) {
    const isPastCode =
      /^[\s)\]}]?$/.test(src.charAt(from)) && /[^\s([{]/.test(src.charAt(from - 1))
    first = last = isPastCode ? from - 1 : from
  }
  const locAt = (i: number) => {
    const { line, columnOffset } = lineColumnAt(state.doc, i)
    return mkLoc(line, columnOffset, i)
  }
  return mkRange(locAt(first), locAt(last))
}

const setMark = StateEffect.define<Range | null>()

/** Underlines the expression the Values panel is about, or nothing. */
export function markQueried(view: EditorView, range: Range | null): void {
  view.dispatch({
    effects: setMark.of(range),
    annotations: Transaction.addToHistory.of(false),
  })
}

/** An edit drops the underline, since the values are then old. */
const queriedMark = StateField.define<DecorationSet>({
  create: () => Decoration.none,
  update(marks, tr) {
    if (tr.docChanged) return Decoration.none
    for (const e of tr.effects) {
      if (!e.is(setMark)) continue
      // A range's end is inclusive; a decoration's is not.
      const to = e.value === null ? 0 : e.value.end.idx + 1
      if (e.value === null || to > tr.state.doc.length) return Decoration.none
      return Decoration.set([
        Decoration.mark({ class: 'cm-queried' }).range(e.value.begin.idx, to),
      ])
    }
    return marks
  },
  provide: (f) => EditorView.decorations.from(f),
})

export const QueryExtension = [
  queriedMark,
  EditorView.baseTheme({
    '.cm-queried': {
      textDecoration: 'underline 2px var(--brand)',
      textUnderlineOffset: '3px',
    },
  }),
]
