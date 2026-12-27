import { EditorState, StateEffect, StateField, type Extension } from '@codemirror/state'
import { Decoration, EditorView, highlightSpecialChars, lineNumbers } from '@codemirror/view'

import { currentTheme } from '../../../theme'
import type { EditorMode } from './modes'
import { editorThemeExtension } from './theme'

/** Says where in the text somebody edited it last, or null if that is not known. */
export const setLastEdit = StateEffect.define<number | null>()

const lastEditLine = Decoration.line({ class: 'cm-last-edit' })

const lastEdit = StateField.define<number | null>({
  create: () => null,
  update(at, tr) {
    // Said anew with each change of the text.
    for (const effect of tr.effects) if (effect.is(setLastEdit)) return effect.value
    return at
  },
})

/** Marks the line of the last edit, and keeps it in the middle. */
const followLastEdit: Extension = [
  lastEdit,
  EditorView.decorations.compute(['doc', lastEdit], (state) => {
    const at = state.field(lastEdit)
    return at === null
      ? Decoration.none
      : Decoration.set(lastEditLine.range(state.doc.lineAt(at).from))
  }),
  // Again when other lines are drawn, since only then it is known how far to the right that
  // is, and when the size changes.
  EditorView.updateListener.of((update) => {
    const { view, state, startState, viewportChanged, geometryChanged } = update
    const at = state.field(lastEdit)
    if (at === null) return
    if (viewportChanged || geometryChanged || at !== startState.field(lastEdit)) centre(view, at)
  }),
  EditorView.baseTheme({
    '.cm-last-edit': {
      backgroundColor: 'var(--editor-active-line)',
      // Not only a color.
      boxShadow: 'inset 3px 0 0 var(--brand)',
    },
  }),
]

/**
 * An editor that only shows a text, for a tile of a lab (#904). A page has one for each of
 * thirty groups, so it does nothing else.
 */
export function mkWatchedEditorState(doc: string, mode: EditorMode): EditorState {
  return EditorState.create({
    doc,
    extensions: [
      lineNumbers(),
      highlightSpecialChars(),
      editorThemeExtension(currentTheme.value),
      EditorState.readOnly.of(true),
      EditorView.editable.of(false),
      mode.language,
      followLastEdit,
    ],
  })
}

/**
 * Has `view` show the place `at` in its middle, and the start of the line too if both fit.
 * CodeMirror's own way of scrolling would also scroll the page around it.
 */
function centre(view: EditorView, at: number): void {
  view.requestMeasure({
    key: centre,
    read: () => {
      const { scrollDOM, documentPadding, defaultCharacterWidth } = view
      const { top, height } = view.lineBlockAt(at)
      // Null if that line is not drawn yet.
      const right = view.coordsAtPos(at)?.right
      const inText = right === undefined
        ? 0
        : right - scrollDOM.getBoundingClientRect().left + scrollDOM.scrollLeft
      return {
        top: documentPadding.top + top + height / 2 - scrollDOM.clientHeight / 2,
        // With room for what comes next.
        left: inText + 4 * defaultCharacterWidth - scrollDOM.clientWidth,
      }
    },
    write: ({ top, left }) => {
      view.scrollDOM.scrollTop = top
      view.scrollDOM.scrollLeft = left
    },
  })
}
