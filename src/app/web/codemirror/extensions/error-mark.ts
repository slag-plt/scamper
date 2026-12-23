import { EditorView } from '@codemirror/view'
import { mkRangeMark } from './range-mark'

/** Shows the code that the error pointed at in the output is about. */
export const errorMark = mkRangeMark('cm-error-mark')

export const ErrorMarkExtension = [
  errorMark.extension,
  EditorView.baseTheme({
    '.cm-error-mark': {
      backgroundColor: 'var(--test-error-bg)',
      outline: '1px solid var(--danger)',
    },
  }),
]
