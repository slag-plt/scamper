import { Extension } from '@codemirror/state'
import { Command, keymap } from '@codemirror/view'
import { formatSource } from '../../../../scheme/format'
import { PRINT_WIDTH } from '../../../../scheme/style'
import { formatMode } from '../../editor-prefs'
import { replaceDocument } from '../replace-document'

/**
 * Reformats the whole document, preserving the selection.
 *
 * This re-flows the file -- it decides where the line breaks go -- where Ctrl-I
 * only re-indents the lines the user already has. Both read their rules from
 * src/scheme/style.ts, so the two never disagree about where a form belongs.
 *
 * How much breaking to do is the person's choice (Edit > Relaxed Formatting),
 * and the panes read the same setting, so a file and a trace are laid out
 * alike.
 */
export const formatScamperDocument: Command = (view) => {
  let formatted: string
  try {
    formatted = formatSource(view.state.doc.toString(), PRINT_WIDTH, formatMode.value)
  } catch {
    // Mid-edit the document is often unparseable; leave it alone.
    return true
  }

  replaceDocument(view, formatted)
  return true
}

export const ReformatExtension: Extension = keymap.of([
  // Prefer Mod on macOS (Cmd) and Ctrl elsewhere
  { key: 'Mod-Shift-i', run: formatScamperDocument },
])
