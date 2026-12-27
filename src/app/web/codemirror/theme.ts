import { HighlightStyle, syntaxHighlighting } from '@codemirror/language'
import { Compartment, type Extension } from '@codemirror/state'
import { EditorView } from '@codemirror/view'
import { tags as t } from '@lezer/highlight'

import type { Theme } from '../../../theme'

// Editor theme.
//
// One set of rules serves both themes: every color is a theme.css token, and
// those are light-dark() pairs that resolve against the active color-scheme. So
// the light and dark extensions differ only in CodeMirror's own `dark` flag,
// which is what tells its extensions (and any add-on that asks) which way round
// the editor is.
//
// Light used to have no theme at all -- it inherited CodeMirror's stock chrome
// and defaultHighlightStyle, so the gutter, selection and syntax colors were
// whatever the library shipped rather than anything the design system chose.
//
// The active theme lives in a Compartment so it can be swapped live (see
// CodeMirrorEditor.vue) without rebuilding editor state.
const editorChrome = {
  '&': { color: 'var(--fg)', backgroundColor: 'var(--surface)' },
  '.cm-content': { caretColor: 'var(--fg)' },
  '.cm-cursor, .cm-dropCursor': { borderLeftColor: 'var(--fg)' },
  '&.cm-focused .cm-selectionBackground, .cm-selectionBackground, .cm-content ::selection':
    { backgroundColor: 'var(--editor-selection)' },
  '.cm-gutters': {
    backgroundColor: 'var(--surface)',
    color: 'var(--editor-gutter-fg)',
    border: 'none',
  },
  '.cm-activeLine': { backgroundColor: 'var(--editor-active-line)' },
  '.cm-activeLineGutter': { backgroundColor: 'var(--editor-active-line)' },
  '.cm-foldPlaceholder': {
    backgroundColor: 'transparent',
    border: 'none',
    color: 'var(--syntax-comment)',
  },
  '.cm-tooltip': {
    backgroundColor: 'var(--surface)',
    border: '1px solid var(--border)',
    color: 'var(--fg)',
  },
  '.cm-tooltip-autocomplete ul li[aria-selected]': {
    backgroundColor: 'var(--surface-hover)',
    color: 'var(--fg)',
  },
}

// Covers exactly the tags extensions/language.ts assigns, which is a closed
// set -- hence no defaultHighlightStyle fallback beneath it, and with it the
// last of the editor's hardcoded light-only colors.
const scamperHighlightStyle = HighlightStyle.define([
  { tag: t.keyword, color: 'var(--syntax-keyword)' },
  { tag: t.variableName, color: 'var(--syntax-variable)' },
  { tag: [t.bool, t.null, t.atom], color: 'var(--syntax-number)' },
  { tag: t.number, color: 'var(--syntax-number)' },
  { tag: [t.string, t.character], color: 'var(--syntax-string)' },
  {
    tag: [t.lineComment, t.comment],
    color: 'var(--syntax-comment)',
    fontStyle: 'italic',
  },
  {
    tag: [t.paren, t.squareBracket, t.brace, t.punctuation],
    color: 'var(--syntax-punctuation)',
  },
])

const lightThemeExtension: Extension = [
  EditorView.theme(editorChrome, { dark: false }),
  syntaxHighlighting(scamperHighlightStyle),
]

const darkThemeExtension: Extension = [
  EditorView.theme(editorChrome, { dark: true }),
  syntaxHighlighting(scamperHighlightStyle),
]

/** The editor theme+highlight extension for a given app theme. */
export function editorThemeExtension(theme: Theme): Extension {
  return theme === 'dark' ? darkThemeExtension : lightThemeExtension
}

/** Compartment holding the active editor theme, for live reconfiguration. */
export const editorThemeCompartment = new Compartment()
