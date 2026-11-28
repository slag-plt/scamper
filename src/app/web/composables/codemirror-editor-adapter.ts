import type { EditorView } from '@codemirror/view'
import { diff } from '@codemirror/merge'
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
import { Loc } from '../../../lpm'
import Scamper, { QUERIES_CHANGED } from '../../../scamper'
import {
  mkFreshEditorState,
  mkNoFileEditorState,
} from '../codemirror/codemirror'
import { modeFor, scamperMode, type EditorMode } from '../codemirror/modes'
import {
  addCommentLayer,
  removeCommentLayer,
} from '../codemirror/extensions/comment'
import { formatScamperDocument } from '../codemirror/extensions/reformat'
import { lineColumnAt, type CursorStatus } from '../codemirror/enclosing-form'
import { syncQueryDecorations } from '../codemirror/extensions/query'
import { setExampleDecorations } from '../codemirror/extensions/examples'
import type { ExampleOutcome } from '../../../scheme/examples'
import { identifierAt } from '../../../scheme/token'

/** Cursor status reported when no code is under the cursor (top of document). */
const TOP_LEVEL: CursorStatus = { line: 1, column: 1, path: [] }

export function createCodeMirrorEditorAdapter(
  view: EditorView,
  dirtyAction: () => void,
  onCursorChange?: (status: CursorStatus) => void,
) {
  let loaded = false
  // How the open file is edited. Kept here rather than read back off the
  // EditorState because the menus ask for it (`status()`) and an extension
  // list cannot be interrogated for what it left out.
  let mode: EditorMode = scamperMode
  const scamper = Scamper.getInstance()
  const onQueriesChanged = () => {
    syncQueryDecorations(view)
  }

  scamper.queryEvents.addEventListener(QUERIES_CHANGED, onQueriesChanged)
  syncQueryDecorations(view)

  return {
    getDoc() {
      return view.state.doc.toString()
    },

    isLoaded() {
      return loaded
    },

    /**
     * Loads `src` into the editor.
     *
     * @param opts.readOnly opens it for looking at rather than editing -- what
     *        an internal file gets (#178), since writing one back would
     *        destroy Scamper's own state.
     * @param opts.filename the name the contents came from, which decides how
     *        the file is edited (#385): a `.scm` file gets the language, the
     *        LSP and the formatter, anything else gets a plain editor. Omitted
     *        means a Scamper program.
     */
    initializeDoc(
      src: string,
      opts: { readOnly?: boolean; filename?: string } = {},
    ) {
      loaded = true
      mode =
        opts.filename === undefined ? scamperMode : modeFor(opts.filename)
      view.setState(
        mkFreshEditorState(src, {
          dirtyAction,
          onCursorChange,
          isReadOnly: opts.readOnly ?? false,
          mode,
        }),
      )
      // setState doesn't fire update listeners; the cursor resets to the top of
      // the document, so report the top-level status.
      onCursorChange?.(TOP_LEVEL)
    },

    initializeDummyDoc() {
      loaded = false
      mode = scamperMode
      view.setState(mkNoFileEditorState(onCursorChange))
      onCursorChange?.(TOP_LEVEL)
    },

    /**
     * Replaces the document with `src` as an ordinary edit rather than a fresh
     * state: a minimal change set derived from a diff, so the cursor keeps its
     * place, the change is undoable, and it marks the file dirty like any
     * other. Used to restore a snapshot from the file's history.
     */
    replaceDoc(src: string) {
      const current = view.state.doc.toString()
      if (current === src) return
      const changes = diff(current, src).map((c) => ({
        from: c.fromA,
        to: c.toA,
        insert: src.slice(c.fromB, c.toB),
      }))
      const changeSet = view.state.changes(changes)
      const sel = view.state.selection.main
      view.dispatch({
        changes,
        selection: {
          anchor: changeSet.mapPos(sel.anchor, 1),
          head: changeSet.mapPos(sel.head, 1),
        },
        scrollIntoView: true,
      })
    },

    /**
     * Replaces `[from, to)` with `text`, as an ordinary edit.
     *
     * What the notebook writes its cells through (#410): a cell is a stretch
     * of this document, so an edit in one is an edit here -- which is what
     * makes it dirty, undoable, and something live evaluation notices, without
     * the notebook having to arrange any of that for itself.
     */
    replaceRange(from: number, to: number, text: string) {
      view.dispatch({ changes: { from, to, insert: text } })
    },

    /**
     * Puts the caret at `idx`.
     *
     * The notebook keeps the file's caret on the cell being typed in (#410),
     * so the commands that work from where the cursor is -- stepping a
     * statement, querying a value, the line and column in the status bar --
     * mean the same thing in either view.
     */
    setCursor(idx: number) {
      const at = Math.max(0, Math.min(idx, view.state.doc.length))
      view.dispatch({ selection: { anchor: at } })
    },

    /**
     * Selects `[from, to)` and scrolls it into view: how the syntax tree panel
     * shows the code a node stands for.
     */
    selectRange(from: number, to: number) {
      const clamp = (i: number) => Math.max(0, Math.min(i, view.state.doc.length))
      view.dispatch({
        selection: { anchor: clamp(from), head: clamp(to) },
        scrollIntoView: true,
      })
    },

    getCursorLoc() {
      const idx = view.state.selection.main.from
      const { line, columnOffset } = lineColumnAt(view.state.doc, idx)
      return new Loc(line, columnOffset, idx)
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
      view.dispatch({ changes: { from, to } })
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

    destroy() {
      scamper.queryEvents.removeEventListener(QUERIES_CHANGED, onQueriesChanged)
    },
  }
}

export type CodeMirrorEditorAdapter = ReturnType<
  typeof createCodeMirrorEditorAdapter
>
