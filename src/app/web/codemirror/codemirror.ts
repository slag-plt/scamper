// Adapted from CodeMirror's basicSetup:
// https://github.com/codemirror/basic-setup/blob/main/src/codemirror.ts

import {
  crosshairCursor,
  drawSelection,
  dropCursor,
  EditorView,
  highlightActiveLine,
  highlightActiveLineGutter,
  highlightSpecialChars,
  keymap,
  lineNumbers,
  rectangularSelection,
} from '@codemirror/view'
import { Compartment, EditorState, Extension } from '@codemirror/state'
import {
  bracketMatching,
  foldGutter,
  foldKeymap,
  indentOnInput,
} from '@codemirror/language'
import { currentTheme } from '../../../theme'
import {
  autoSuggest,
  editorFontSize,
  editorWordWrap,
  vimBindings,
} from '../editor-prefs'
import {
  defaultKeymap,
  history,
  historyKeymap,
  indentLess,
  indentSelection,
  simplifySelection,
  temporarilySetTabFocusMode,
} from '@codemirror/commands'
import { highlightSelectionMatches, searchKeymap } from '@codemirror/search'
import {
  autocompletion,
  closeBrackets,
  closeBracketsKeymap,
  completionKeymap,
} from '@codemirror/autocomplete'
import { lintGutter, lintKeymap } from '@codemirror/lint'
import { unifiedMergeView } from '@codemirror/merge'
import { vim } from '@replit/codemirror-vim'
import type { Awareness } from 'y-protocols/awareness'
import type * as Y from 'yjs'
import { boundTo, isFromElsewhere, viewOnly } from './binding'
import { raiseFlags } from './flags'
import { ScamperSupport } from './extensions/language'
import { scamperMode, type EditorMode } from './modes'
import { editorThemeCompartment, editorThemeExtension } from './theme'
import { CommentExtension } from './extensions/comment'
import { IndentationExtension } from './extensions/indentation'
import { ReformatExtension } from './extensions/reformat'
import { ErrorMarkExtension } from './extensions/error-mark'
import { QueryExtension } from './extensions/query'
import {
  ExampleExtension,
  ExampleMarkTheme,
} from './extensions/examples'
import { scamperLspExtensions } from './lsp'
import {
  cursorStatus,
  dedupeCursorStatus,
  type CursorStatus,
} from './enclosing-form'

/**
 * Compartments for the preferences in editor-prefs. They are reconfigured live
 * while a file is open; a file opened afterwards gets the same values through
 * {@link mkExtensions}, which reads editor-prefs directly.
 */
export const fontSizeCompartment = new Compartment()
export const wordWrapCompartment = new Compartment()
export const completionCompartment = new Compartment()
export const vimCompartment = new Compartment()

/** The editor's font-size extension for a given size in pixels. */
export function fontSizeExtension(px: number): Extension {
  return EditorView.theme({
    '&': { fontSize: `${String(px)}px` },
  })
}

/** The line-wrapping extension, or nothing when lines should scroll instead. */
export function wordWrapExtension(on: boolean): Extension {
  return on ? EditorView.lineWrapping : []
}

/**
 * The completion extension, offering suggestions as you type or only when
 * asked for them with Ctrl+Space (#449).
 *
 * Always present either way: it is what the completion keymap and the language
 * server's own completions run through, so turning it off is a matter of
 * `activateOnTyping` rather than of leaving it out.
 */
export function completionExtension(auto: boolean): Extension {
  return autocompletion({ activateOnTyping: auto })
}

/**
 * Says outright where a cut leaves the caret, which CodeMirror otherwise leaves
 * to be worked out from the text removed. Vim looks again at the selection only
 * when an edit sets one, so without this it stays in visual mode over text that
 * is gone, and its next command deletes code nobody selected.
 */
const cutSetsCaret = EditorState.transactionFilter.of((tr) =>
  tr.isUserEvent('delete.cut') && tr.selection === undefined
    ? [tr, { selection: tr.newSelection, sequential: true }]
    : tr,
)

/** Vim's key bindings, with a line below the editor naming the mode, or nothing. */
export function vimExtension(on: boolean): Extension {
  return on ? [vim({ status: true }), cutSetsCaret] : []
}

/**
 * The elements with the name of the editor and how to leave it, for a screen
 * reader. They are in CodeMirrorEditor.vue, which keeps them up to date.
 */
export const EDITOR_NAME_ID = 'editor-name'
export const EDITOR_KEYS_ID = 'editor-keys'

/**
 * After Escape, Tab leaves the editor, for two seconds. CodeMirror sees to that,
 * unless the key had something else to do, such as closing a popup. Dropping a
 * selection should not count as that.
 */
const escapeThenTab = keymap.of([{
  key: 'Escape',
  run: (view) => simplifySelection(view) && temporarilySetTabFocusMode(view),
}])

export interface EditorStateConfig {
  /** Told of each edit, and whether it was made in this editor or elsewhere. */
  dirtyAction: (isFromElsewhere: boolean) => void
  /** Notified with the cursor's status whenever the cursor moves or edits. */
  onCursorChange?: (status: CursorStatus) => void
  isReadOnly: boolean
  /** How this file is edited -- see {@link modeFor}. */
  mode: EditorMode
}

function mkExtensions(config: EditorStateConfig): Extension {
  // Per-state deduper (mkExtensions runs once per state creation), so redundant
  // updates -- e.g. an edit that leaves the cursor put -- don't re-notify.
  const notifyCursor = config.onCursorChange
    ? dedupeCursorStatus(config.onCursorChange)
    : undefined
  const { isScamper } = config.mode
  return [
    // Ahead of every keymap below, so that in normal mode a key means what it
    // means in Vim. A key Vim has no use for still falls through to them.
    vimCompartment.of(vimExtension(vimBindings.value)),
    // basicSetup
    lineNumbers(),
    highlightActiveLineGutter(),
    highlightSpecialChars(),
    history(),
    foldGutter(),
    drawSelection(),
    dropCursor(),
    EditorState.allowMultipleSelections.of(true),
    indentOnInput(),
    editorThemeCompartment.of(editorThemeExtension(currentTheme.value)),
    fontSizeCompartment.of(fontSizeExtension(editorFontSize.value)),
    wordWrapCompartment.of(wordWrapExtension(editorWordWrap.value)),
    rectangularSelection(),
    crosshairCursor(),
    highlightActiveLine(),
    highlightSelectionMatches(),
    escapeThenTab,
    keymap.of([
      ...closeBracketsKeymap,
      ...defaultKeymap,
      ...searchKeymap,
      ...historyKeymap,
      ...foldKeymap,
      ...completionKeymap,
      ...lintKeymap,
    ]),
    // Ctrl-; adds a layer of semicolons and Ctrl-Shift-; takes one away
    // (#662). Not inside the isScamper block below: both commands ask the
    // language for its comment marker and decline when it has none, so a text
    // file needs no special case.
    CommentExtension,
    config.isReadOnly ? viewOnly : [],
    EditorView.contentAttributes.of({
      'aria-labelledby': EDITOR_NAME_ID,
      // In other files Tab always moves on, so there is nothing to say.
      ...(isScamper ? { 'aria-describedby': EDITOR_KEYS_ID } : {}),
    }),
    // Highlighting for whatever this file is -- Scheme, Markdown, CSV, or
    // nothing at all for a text file we have no grammar for (#385).
    config.mode.language,
    EditorView.updateListener.of((update) => {
      if (update.docChanged) {
        const edits = update.transactions.filter((tr) => tr.docChanged)
        config.dirtyAction(edits.every(isFromElsewhere))
      }
      if (notifyCursor && (update.selectionSet || update.docChanged)) {
        notifyCursor(cursorStatus(update.state))
      }
    }),
    // Everything below is about editing a *Scamper program*, so a file that is
    // not one gets none of it: no diagnostics from a language it is not
    // written in, no formatter that would rewrite it as Scheme, and no
    // bracket matching where brackets mean nothing (#385).
    isScamper
      ? [
          // Gutter markers for lint diagnostics -- easier to spot than the
          // inline squiggles alone. Colored by severity, messages on hover.
          lintGutter(),
          bracketMatching(),
          closeBrackets(),
          completionCompartment.of(completionExtension(autoSuggest.value)),
          ReformatExtension,
          // Ctrl-I re-indents the whole document.
          IndentationExtension,
          // TODO: probably extend this out into a separate extension file
          keymap.of([
            // Tab re-indents the selected lines rather than adding an indent
            // unit, matching DrRacket. Shift-Tab still outdents, for the rare
            // line the indenter cannot place.
            { key: 'Tab', run: indentSelection, shift: indentLess },
            {
              key: "'",
              run: (view) => {
                const { from, to } = view.state.selection.main
                view.dispatch({
                  changes: { from, to, insert: "'" },
                  selection: { anchor: from + 1 },
                })
                return true
              },
            },
          ]),
          // In-process LSP features: hover, completion, signature help, and
          // diagnostics (which feed the lintGutter above). See codemirror/lsp.
          scamperLspExtensions(),
          QueryExtension,
          ErrorMarkExtension,
          // Checking an @example against the code it documents (#374) is
          // likewise only meaningful in a program.
          ExampleExtension,
          ExampleMarkTheme,
        ]
      : [],
  ]
}

/**
 * An editor of `text`: an edit to either shows in the other.
 * @param awareness where others are in it, if they can be
 */
export function mkFreshEditorState(
  text: Y.Text,
  config: EditorStateConfig,
  awareness: Awareness | null = null,
): EditorState {
  return EditorState.create({
    doc: text.toString(),
    extensions: [
      boundTo(text, awareness),
      awareness === null ? [] : raiseFlags(awareness),
      mkExtensions(config),
    ],
  })
}

/**
 * A read-only state showing `doc` with the edits that turned `original` into
 * it marked inline, for previewing a file's saved history.
 *
 * Deliberately far smaller than {@link mkFreshEditorState}: an old version is
 * being read, not worked on, so it gets no LSP, lint, queries, or editing
 * keymaps -- diagnostics against a snapshot would be noise at best.
 */
export function mkDiffEditorState(doc: string, original: string): EditorState {
  return EditorState.create({
    doc,
    extensions: [
      lineNumbers(),
      highlightSpecialChars(),
      editorThemeCompartment.of(editorThemeExtension(currentTheme.value)),
      EditorState.readOnly.of(true),
      EditorView.editable.of(false),
      ScamperSupport(),
      unifiedMergeView({ original, mergeControls: false }),
    ],
  })
}

/** An editor without a file, which something else covers, so nobody gets into it. */
export function mkNoFileEditorState(
  onCursorChange?: (status: CursorStatus) => void,
): EditorState {
  return EditorState.create({
    extensions: [
      mkExtensions({
        dirtyAction: () => {
          /* empty */
        },
        onCursorChange,
        isReadOnly: true,
        mode: scamperMode,
      }),
      EditorView.editable.of(false),
      EditorView.contentAttributes.of({ 'aria-hidden': 'true' }),
    ],
  })
}
