import type { EditorState } from '@codemirror/state'
import { EditorView } from '@codemirror/view'
import { mkLoc, mkRange, type Range } from '../../../../lpm'
import { lineColumnAt } from '../enclosing-form'
import { mkRangeMark } from './range-mark'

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

/** Underlines the expression the Values panel is about. */
export const queriedMark = mkRangeMark('cm-queried')

export const QueryExtension = [
  queriedMark.extension,
  EditorView.baseTheme({
    '.cm-queried': {
      textDecoration: 'underline 2px var(--brand)',
      textUnderlineOffset: '3px',
    },
  }),
]
