import { standardKeymap } from '@codemirror/commands'
import { EditorState, StateEffect, StateField, type Extension } from '@codemirror/state'
import {
  Decoration,
  EditorView,
  highlightActiveLine,
  highlightActiveLineGutter,
  highlightSpecialChars,
  keymap,
  lineNumbers,
} from '@codemirror/view'
import type { Awareness } from 'y-protocols/awareness'
import type * as Y from 'yjs'

import { currentTheme } from '../../../theme'
import { boundTo, viewOnly } from './binding'
import { raiseFlags } from './flags'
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

/** How a text of this kind looks. */
const looksOf = (mode: EditorMode): Extension => [
  lineNumbers(),
  highlightSpecialChars(),
  editorThemeExtension(currentTheme.value),
  mode.language,
]

/**
 * An editor that only shows a text, for a tile of a lab (#904). A page has one for each of
 * thirty groups, so it does nothing else.
 */
export function mkWatchedEditorState(doc: string, mode: EditorMode): EditorState {
  return EditorState.create({
    doc,
    extensions: [
      looksOf(mode),
      EditorState.readOnly.of(true),
      EditorView.editable.of(false),
      followLastEdit,
    ],
  })
}

/**
 * Keeps what one looks at in its place while others type above it. CodeMirror does that
 * itself when it measures, but only if something has asked it to, and if that is before its
 * next update, which can come with the cursor of whoever typed.
 */
const staysInPlace = EditorView.updateListener.of(({ docChanged, view }) => {
  if (!docChanged) return
  view.requestMeasure({ read: () => undefined })
  // Has it measure now.
  view.elementAtHeight(0)
})

/**
 * An editor to look around in a text that others edit (#904). What they type shows as they
 * do, and where they are.
 * @param options.at where the cursor is at first
 * @param options.awareness who is where, if that is known
 * @param options.label what a screen reader calls it, asked at each update
 */
export function mkPreviewState(
  text: Y.Text,
  mode: EditorMode,
  { at, awareness, label }: { at: number; awareness: Awareness | null; label: () => string },
): EditorState {
  return EditorState.create({
    doc: text.toJSON(),
    selection: { anchor: at },
    extensions: [
      boundTo(text, awareness),
      awareness === null ? [] : raiseFlags(awareness),
      looksOf(mode),
      viewOnly,
      EditorView.contentAttributes.of(() => ({ 'aria-label': label() })),
      highlightActiveLine(),
      highlightActiveLineGutter(),
      staysInPlace,
      keymap.of(standardKeymap),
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
