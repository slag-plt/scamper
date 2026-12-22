import type { CodeMirrorEditorAdapter } from '../../src/app/web/composables/codemirror-editor-adapter'
import type { ExampleOutcome } from '../../src/scheme/examples'
import { noRange, type Range } from '../../src/lpm'

export const mockEditorHandle: {
  adapter: CodeMirrorEditorAdapter | null
  /**
   * Names of the editing commands driven through the adapter since the editor
   * mounted, in order -- how a test checks that a menu item reached the editor
   * without asserting on what CodeMirror would have done.
   */
  commands: string[]
  /**
   * The enclosing-form path the stub editor reports as its cursor status.
   *
   * Empty by default, which is what the IDE reads as "the cursor is not inside
   * a statement" -- so stepping is unavailable unless a test says otherwise.
   * Set it before mounting, and put it back afterwards.
   */
  cursorPath: string[]
  /** The `@example` marks the IDE last asked the editor to draw (issue #374). */
  exampleMarks: ExampleOutcome[]
  /** The range the IDE last asked the editor to select, half-open. */
  selection: { from: number; to: number } | null
  /** What a test has highlighted for the Values panel to be asked about. */
  highlighted: Range
  /** The expression the IDE last asked the editor to underline. */
  queried: Range | null
} = {
  adapter: null,
  commands: [],
  cursorPath: [],
  exampleMarks: [],
  selection: null,
  highlighted: noRange,
  queried: null,
}
