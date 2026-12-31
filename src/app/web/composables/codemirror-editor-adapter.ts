import { EditorView } from '@codemirror/view'
import {
  redo,
  redoDepth,
  toggleComment,
  undo,
  undoDepth,
} from '@codemirror/commands'
import { foldAll, unfoldAll } from '@codemirror/language'
import { gotoLine, openSearchPanel } from '@codemirror/search'
import { findReferences, jumpToDefinition } from '@codemirror/lsp-client'
import type { Awareness } from 'y-protocols/awareness'
import type * as Y from 'yjs'
import type { Range, ScamperError } from '../../../lpm'
import {
  mkFreshEditorState,
  mkNoFileEditorState,
} from '../codemirror/codemirror'
import { replaceDocument } from '../codemirror/replace-document'
import { modeFor, scamperMode, type EditorMode } from '../codemirror/modes'
import {
  addCommentLayer,
  removeCommentLayer,
} from '../codemirror/extensions/comment'
import { formatScamperDocument } from '../codemirror/extensions/reformat'
import { cursorStatus, type CursorStatus } from '../codemirror/enclosing-form'
import { errorMark } from '../codemirror/extensions/error-mark'
import { queriedMark, queriedRange } from '../codemirror/extensions/query'
import { folderOf } from '../../../fs/fs'
import {
  addRuntimeError,
  clearRuntimeErrors,
  setLspFolder,
  updateCodeProblems,
} from '../codemirror/lsp'
import { setExampleDecorations } from '../codemirror/extensions/examples'
import type { ExampleOutcome } from '../../../scheme/examples'
import { identifierAt } from '../../../scheme/token'
import { editTo } from '../../../live/text'

export function createCodeMirrorEditorAdapter(
  view: EditorView,
  dirtyAction: (isFromElsewhere: boolean) => void,
  onCursorChange?: (status: CursorStatus) => void,
) {
  let loaded = false
  let openText: Y.Text | null = null
  // How the open file is edited. Kept here rather than read back off the
  // EditorState because the menus ask for it (`status()`) and an extension
  // list cannot be interrogated for what it left out.
  let mode: EditorMode = scamperMode

  return {
    getDoc() {
      return view.state.doc.toString()
    },

    isLoaded() {
      return loaded
    },

    /**
     * Opens `text` in the editor, which from then on edits it.
     *
     * @param opts.readOnly opens it for looking at rather than editing -- what
     *        an internal file gets (#178), since writing one back would
     *        destroy Scamper's own state.
     * @param opts.filename the name the contents came from, which decides
     *        where its imports are looked up (#570) and how the file is
     *        edited (#385): a `.scm` file gets the language, the
     *        LSP and the formatter, anything else gets a plain editor. Omitted
     *        means a Scamper program.
     * @param opts.awareness where others are in the text, if they can be
     * @param opts.isAgain that it is the file that is open already, so the editor
     *        stays where it is in it: someone may be typing.
     */
    openDocument(
      text: Y.Text,
      opts: {
        readOnly?: boolean
        filename?: string
        awareness?: Awareness | null
        isAgain?: boolean
      } = {},
    ) {
      const { anchor, head } = view.state.selection.main
      const place = view.scrollSnapshot()
      loaded = true
      openText = text
      mode =
        opts.filename === undefined ? scamperMode : modeFor(opts.filename)
      setLspFolder(folderOf(opts.filename ?? ''))
      view.setState(
        mkFreshEditorState(text, {
          dirtyAction,
          onCursorChange,
          isReadOnly: opts.readOnly ?? false,
          mode,
        }, opts.awareness),
      )
      // setState doesn't fire update listeners.
      onCursorChange?.(cursorStatus(view.state))
      if (opts.isAgain) {
        this.selectRange(anchor, head)
        view.dispatch({ effects: place })
      }
    },

    initializeDummyDoc() {
      loaded = false
      openText = null
      mode = scamperMode
      view.setState(mkNoFileEditorState(onCursorChange))
      onCursorChange?.(cursorStatus(view.state))
    },

    /**
     * Turns the document into `contents`, as an edit that can be undone. Used to
     * restore a snapshot from the file's history, and to show a newer version
     * from another computer.
     */
    replaceDoc(contents: string) {
      // An editor for looking only shows edits of the text, and takes none itself.
      if (view.state.readOnly && openText !== null) editTo(openText, contents)
      else replaceDocument(view, contents)
    },

    /**
     * Selects `[from, to)` and scrolls it into view: how the syntax tree panel
     * shows the code a node stands for, and the output the code an error is
     * about.
     */
    selectRange(from: number, to: number) {
      const clamp = (i: number) => Math.max(0, Math.min(i, view.state.doc.length))
      view.dispatch({
        selection: { anchor: clamp(from), head: clamp(to) },
        scrollIntoView: true,
      })
    },

    /** What the Values panel is being asked about; see `queriedRange`. */
    getQueriedRange() {
      return queriedRange(view.state)
    },

    /** Underlines the expression the Values panel is showing, or nothing. */
    markQueried(range: Range | null) {
      queriedMark.set(view, range)
    },

    /** Marks the code that an error pointed at in the output is about. */
    markError(range: Range | null) {
      errorMark.set(view, range)
    },

    /**
     * Underlines an error that running `src` reported (#43), as long as the
     * document still reads that way.
     */
    addRuntimeError(src: string, e: ScamperError) {
      addRuntimeError(src, e)
    },

    clearRuntimeErrors() {
      clearRuntimeErrors()
    },

    /** Brings `codeProblems` up to date with the text, and with the files that it imports. */
    updateCodeProblems,

    /**
     * Has `change` make the editor larger or smaller, and scrolls it if the cursor
     * would be out of sight only because of that.
     */
    async keepCursorInView(change: () => Promise<void>) {
      const { head } = view.state.selection.main
      const at = view.coordsAtPos(head)
      const { top, bottom } = view.scrollDOM.getBoundingClientRect()
      const isInView = at !== null && at.bottom > top && at.top < bottom
      await change()
      if (!isInView) return
      view.dispatch({
        effects: EditorView.scrollIntoView(
          Math.min(head, view.state.doc.length), { y: 'nearest', yMargin: 24 }),
      })
    },

    coordsAtIdx(idx: number) {
      return view.coordsAtPos(idx)
    },

    // ---------- editing commands ----------
    //
    // The editor's own keymap already binds all of these; they are exposed here
    // so the menu bar and the right-click menu can invoke them by name instead
    // of each reaching into the EditorView and reimplementing them.

    focus() {
      view.focus()
    },

    /** What the menus need to grey the right items out. */
    status() {
      const sel = view.state.selection.main
      return {
        readOnly: view.state.readOnly,
        hasSelection: !sel.empty,
        canUndo: undoDepth(view.state) > 0,
        canRedo: redoDepth(view.state) > 0,
        // Formatting, go-to-definition and find-references are all about a
        // Scamper program; on any other file the menus grey them out (#385).
        isScamper: mode.isScamper,
        // Go-to-definition and find-references only mean something on a name.
        onIdentifier:
          identifierAt(view.state.doc.toString(), sel.head) !== undefined,
      }
    },

    undo() {
      undo(view)
    },
    redo() {
      redo(view)
    },

    copy() {
      const { from, to } = view.state.selection.main
      void navigator.clipboard
        .writeText(view.state.sliceDoc(from, to))
        .catch(() => {
          /* clipboard write unavailable or denied */
        })
    },

    async cut() {
      const { from, to } = view.state.selection.main
      try {
        await navigator.clipboard.writeText(view.state.sliceDoc(from, to))
      } catch {
        return // don't delete the text if it couldn't be copied to the clipboard
      }
      // Named as CodeMirror names its own cut, which the Vim bindings look for.
      view.dispatch({ changes: { from, to }, userEvent: 'delete.cut' })
    },

    paste() {
      void navigator.clipboard
        .readText()
        .then((text) => {
          const { from, to } = view.state.selection.main
          view.dispatch({
            changes: { from, to, insert: text },
            selection: { anchor: from + text.length },
          })
        })
        .catch(() => {
          /* clipboard read unavailable or denied */
        })
    },

    selectAll() {
      view.dispatch({ selection: { anchor: 0, head: view.state.doc.length } })
    },

    find() {
      openSearchPanel(view)
    },

    /**
     * Opens the same panel `find` does -- CodeMirror has one search panel and
     * it carries the replace fields -- but puts the cursor in the replace box,
     * which is the whole difference between the two menu items.
     */
    replace() {
      openSearchPanel(view)
      // The panel is added to the DOM by the dispatch above, so the query has
      // to wait for it; requestAnimationFrame is enough and needs no timer.
      requestAnimationFrame(() => {
        view.dom
          .querySelector<HTMLInputElement>('.cm-search input[name="replace"]')
          ?.select()
      })
    },

    goToLine() {
      gotoLine(view)
    },

    toggleComment() {
      toggleComment(view)
    },

    /**
     * Ctrl-; and Ctrl-Shift-;: one more semicolon on each selected line, or one
     * fewer (#662). Two commands rather than the toggle above because comment
     * depth means something here -- `;;;` opens a docstring -- so a toggle can
     * only ever take a layer off.
     */
    addComment() {
      addCommentLayer(view)
    },
    removeComment() {
      removeCommentLayer(view)
    },

    format() {
      formatScamperDocument(view)
    },

    foldAll() {
      foldAll(view)
    },
    unfoldAll() {
      unfoldAll(view)
    },

    /**
     * Draws the pass/fail marks for the file's `@example` lines (issue #374).
     * An empty list clears them.
     */
    setExampleMarks(outcomes: readonly ExampleOutcome[]) {
      setExampleDecorations(view, outcomes)
    },

    goToDefinition() {
      jumpToDefinition(view)
    },
    findReferences() {
      findReferences(view)
    },
  }
}

export type CodeMirrorEditorAdapter = ReturnType<
  typeof createCodeMirrorEditorAdapter
>
