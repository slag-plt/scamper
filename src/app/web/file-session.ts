import type * as FS from '../../fs'
import { fingerprint, isHiddenName } from '../../fs/fs'
import type { History, Snapshot } from '../../history'
import { addsNothing } from '../../history/policy'
import { saveKeepingBoth } from './keep-both'
import type { UnsavedEdits } from './unsaved-edits'

/**
 * The FileSession owns the IDE's file lifecycle: which file is currently open,
 * the autosave timer, and the save/delete/rename operations that read from the
 * editor and write to the file system.
 *
 * It is also where a file's save history is recorded (see src/history/), since
 * this is the one place the editor's contents reach storage.
 *
 * The key invariant it enforces is that saves, deletes, renames and replacements
 * take turns. On OPFS, an in-flight save holds a writable lock on the file, so
 * removing it mid-save throws `NoModificationAllowedError` and the delete silently
 * fails. Serializing here fixes both file-system backends uniformly (see issue
 * #184).
 *
 * The other is that a save to the server only ever replaces what this session
 * last saw in the file. If the file was changed on another computer, the editor's
 * text goes to a file of its own, and both are kept (issue #884).
 *
 * And a file stays open until its edits are saved, whatever is done with it, so
 * that a save that fails costs nothing (issue #886). Until then the browser keeps
 * them too, in case the page does not live to save them (issue #363).
 *
 * The session depends only on an injected `FS.t`, its paired `History`, and
 * small editor callbacks, so it is framework-free and unit-testable without
 * mounting a Vue component.
 */

/** Editor callbacks the session reads from when saving. */
export interface EditorHooks {
  /** @returns the current document text in the editor */
  getDoc: () => string
  /** @returns true iff the editor is loaded and safe to read from */
  isEditorLoaded: () => boolean
}

export interface FileSessionOptions {
  /** Autosave interval in milliseconds. */
  autosaveIntervalMs?: number
  /** Called when a save fails so the host can surface the error. */
  onSaveError?: (error: Error) => void
  /** Called when a save worked, or there was nothing left to save. */
  onSaved?: () => void
  /**
   * Called when `filename` was changed somewhere else as well as in the editor,
   * whose text is now saved as `copy`. That is the open file from then on.
   */
  onKeptBoth?: (filename: string, copy: string) => void
  /**
   * Whether a save can reach its file system at all. Defaults to always.
   *
   * This is how the offline state pauses autosave (issue #357): the timer keeps
   * running and every tick simply declines, so reconnecting resumes saving on
   * the next tick with no timer to restart. Left as a predicate rather than a
   * `pause()` call because the reason to decline is not the session's to know.
   */
  canSave?: () => boolean
  /** Where edits are kept until they are saved, for files on a server. */
  unsavedEdits?: UnsavedEdits | null
}

const DEFAULT_AUTOSAVE_INTERVAL_MS = 3000

/** What a session knows about the file it has open. */
interface Known {
  filename: string
  /** What the file held when it was last loaded or saved here. */
  contents: string
  /** Whether they were loaded, so that the history may not have them. */
  isLoaded: boolean
  /**
   * Fingerprints of what was sent since without an answer. Losing the connection can lose just
   * the reply, so any of it may be in the file and must not pass for a change
   * that someone else made.
   */
  sent: Set<string>
}

/**
 * @returns `contents` as the editor has them, which has just one kind of line
 *          break, whatever the file has
 */
function inEditor(contents: string): string {
  return contents.replace(/\r\n?/g, '\n')
}

/**
 * The open file has edits that could not be saved, so it is still open. What
 * went wrong with the save has gone to `onSaveError`.
 */
export class UnsavedEditsError extends Error {
  constructor() {
    super('The open file has changes that could not be saved')
    this.name = 'UnsavedEditsError'
  }
}

export class FileSession {
  private fs: FS.t
  private history: History
  private editor: EditorHooks
  private autosaveIntervalMs: number
  private onSaveError?: (error: Error) => void
  private onSaved?: () => void
  private onKeptBoth?: (filename: string, copy: string) => void
  private canSave: () => boolean
  private unsavedEdits: UnsavedEdits | null

  private currentFile: string | null = null
  // Null, or about some other file, if the open one was not loaded through here.
  private known: Known | null = null
  private autosaveId: ReturnType<typeof setInterval> | null = null
  // The save, rename, delete or replacement that is running, if any. They take
  // turns, so that the writable is closed before the file is removed, and no save
  // goes to a name that is about to change.
  private inFlight: Promise<void> | null = null
  // The newest snapshot of the open file, so a save that adds nothing to its
  // history costs no reads -- and, on a server-backed history, no request at
  // all. Dropped whenever the file it describes changes identity (switch,
  // delete, rename), as src/history/ requires.
  private historyHead: { filename: string; head: Snapshot | null } | null = null

  constructor(
    fs: FS.t,
    history: History,
    editor: EditorHooks,
    options: FileSessionOptions = {},
  ) {
    this.fs = fs
    this.history = history
    this.editor = editor
    this.autosaveIntervalMs =
      options.autosaveIntervalMs ?? DEFAULT_AUTOSAVE_INTERVAL_MS
    this.onSaveError = options.onSaveError
    this.onSaved = options.onSaved
    this.onKeptBoth = options.onKeptBoth
    this.canSave = options.canSave ?? (() => true)
    this.unsavedEdits = options.unsavedEdits ?? null
  }

  /** @returns the name of the currently open file, or null if none. */
  getCurrentFile(): string | null {
    return this.currentFile
  }

  /** Sets the currently open file without touching the file system. */
  setCurrentFile(filename: string | null): void {
    this.currentFile = filename
    // Nothing of a file that was closed without saving it.
    this.keepEdits()
  }

  // ---------- autosave ----------

  /** Starts the autosave timer if it isn't already running. */
  startAutosave(): void {
    this.autosaveId ??= setInterval(() => {
      void this.save()
    }, this.autosaveIntervalMs)
  }

  /**
   * Stops the autosave timer. Note this does NOT wait for an in-flight save;
   * callers that need the save to finish should `await settle()`.
   */
  stopAutosave(): void {
    if (this.autosaveId !== null) {
      clearInterval(this.autosaveId)
      this.autosaveId = null
    }
  }

  /** @returns true iff the autosave timer is currently running. */
  isAutosaving(): boolean {
    return this.autosaveId !== null
  }

  // ---------- saving ----------

  /** Notes that `filename` holds `contents`, as it was just loaded or saved. */
  private know(filename: string, contents: string, isLoaded: boolean): void {
    this.known = { filename, contents, isLoaded, sent: new Set() }
  }

  /** @returns what is known about the open file, if it was loaded through here. */
  private knownOpen(): Known | null {
    return this.known?.filename === this.currentFile ? this.known : null
  }

  /** @returns whether the open file has the editor's text, as far as is known. */
  private isSaved(): boolean {
    const known = this.knownOpen()
    // With a save unanswered, the file may have that text instead.
    if (known?.sent.size !== 0) return false
    return inEditor(known.contents) === this.editor.getDoc()
  }

  /** @returns whether the editor has edits that are not in the open file. */
  private hasUnsavedEdits(): boolean {
    return (
      this.knownOpen() !== null &&
      this.editor.isEditorLoaded() &&
      !this.isSaved()
    )
  }

  /** Keeps the editor's edits in the browser, for as long as they are not saved. */
  private keepEdits(): void {
    const known = this.knownOpen()
    if (known === null || !this.hasUnsavedEdits()) {
      this.unsavedEdits?.drop()
      return
    }
    this.unsavedEdits?.keep({
      filename: known.filename,
      contents: this.editor.getDoc(),
      seen: [fingerprint(known.contents), ...known.sent],
    })
  }

  /**
   * @returns whether the editor has edits that cannot be saved for now, and that
   *          closing Scamper would lose
   */
  hasStrandedEdits(): boolean {
    return !this.canSave() && this.hasUnsavedEdits()
  }

  /**
   * Saves the current file if it has changed, coalescing with any in-flight save
   * so at most one write is outstanding at a time. Resolves once the write has
   * settled, or at once if `canSave` says there is nowhere to write to.
   * @param options.force takes a history snapshot even inside the merge window
   *        (see src/history/). A save that coalesces with one already in
   *        flight cannot force, since that save is already past this point.
   */
  async save(options: { force?: boolean } = {}): Promise<void> {
    if (this.inFlight) {
      // That save can be of older text, and the page may be about to close.
      this.keepEdits()
      await this.settle()
      return
    }
    await this.saveNext(options.force ?? false)
  }

  /** Saves as `save` does, but after whatever is running, not along with it. */
  private async saveNext(force: boolean): Promise<void> {
    await this.exclusively(async () => {
      const filename = this.currentFile
      if (filename === null || !this.editor.isEditorLoaded()) return
      // An internal file is viewable but never written back (#178). These hold
      // Scamper's own state -- a file's saved history above all -- and autosave
      // would put the editor's buffer over one a few seconds after it was opened
      // to look at, silently destroying every saved version of the real file.
      if (isHiddenName(filename)) return
      this.keepEdits()
      // Nowhere to write to, so declining is the whole behaviour: an autosave
      // that tried anyway would produce one failed request every few seconds and
      // save nothing for its trouble.
      if (!this.canSave()) return

      const doc = this.editor.getDoc()
      const unchanged = this.isSaved()
      const before = this.knownOpen()
      let savedAs: string
      try {
        savedAs = unchanged ? filename : await this.write(filename, doc)
      } catch (e) {
        // Unless the student has closed the file meanwhile, edits and all.
        if (e instanceof Error && this.currentFile === filename) this.onSaveError?.(e)
        // A save that failed is not history.
        return
      }
      // Or what was typed while that ran.
      this.keepEdits()
      this.onSaved?.()
      if (!unchanged && savedAs === filename && before?.isLoaded) {
        // The page that saved this version may have closed before it could record
        // it, and then keeps it as unsaved until it finds it here (#363).
        await this.recordHistory(filename, inEditor(before.contents), true, false)
      }
      await this.recordHistory(savedAs, doc, force, unchanged)
    })
  }

  /**
   * Writes `doc` to the open file `filename`, or to a copy if someone else has
   * changed the file.
   * @returns the name of the file that `doc` is in
   */
  private async write(filename: string, doc: string): Promise<string> {
    const known = this.knownOpen()
    if (known === null) {
      await this.fs.saveFile(filename, doc)
      this.know(filename, doc, false)
      return filename
    }

    known.sent.add(fingerprint(doc))
    const savedAs = await saveKeepingBoth(
      this.fs, filename, doc, known.sent, known.contents)
    this.know(savedAs, doc, false)
    if (savedAs !== filename) {
      this.currentFile = savedAs
      this.historyHead = null
      this.onKeptBoth?.(filename, savedAs)
    }
    return savedAs
  }

  /**
   * Looks for a newer version of the open file, saved somewhere else. One is
   * taken only if the editor has nothing unsaved.
   * @returns the newer contents, which the caller puts in the editor, or null
   */
  async takeNewer(): Promise<string | null> {
    if (!this.canSave()) return null
    await this.settle()
    const known = this.knownOpen()
    if (known === null || !this.isSaved()) return null
    const contents = await this.fs.loadFile(known.filename)
    // The student may have started typing meanwhile, or opened another file.
    if (known !== this.knownOpen() || !this.isSaved()) return null
    if (contents === known.contents) return null
    this.know(known.filename, contents, true)
    this.historyHead = null
    return contents
  }

  /**
   * Records the just-saved contents as a snapshot of `filename`. A history is
   * a convenience, so a failure here is swallowed: the file itself saved, and
   * taking over the screen with an error would cost more than a missing entry.
   * @param unchanged whether the save had nothing to write. There can still be
   *        something to record, since the last edits before a pause are often too
   *        recent for a snapshot when they are saved.
   */
  private async recordHistory(
    filename: string,
    contents: string,
    force: boolean,
    unchanged: boolean,
  ): Promise<void> {
    try {
      const now = new Date()
      const knownHead =
        this.historyHead?.filename === filename ? this.historyHead.head : undefined
      if (unchanged && knownHead) {
        if (addsNothing(knownHead, contents, now, force)) return
        // Someone else's newer version must not be followed by this one.
        if (inEditor(await this.fs.loadFile(filename)) !== contents) return
      }
      const { head } = await this.history.record(filename, contents, now, {
        force,
        ...(knownHead === undefined ? {} : { knownHead }),
      })
      this.historyHead = { filename, head }
    } catch {
      // Deliberately ignored; see above.
    }
  }

  /** Waits for whatever is running, so that no writable is open. */
  async settle(): Promise<void> {
    while (this.inFlight) {
      try {
        await this.inFlight
      } catch {
        // For whoever started it.
      }
    }
  }

  /** Runs `operation` once nothing else is running, and makes others wait for it. */
  private async exclusively(operation: () => Promise<void>): Promise<void> {
    // Not at all if nothing is: a save made while the page closes has to send its
    // request at once.
    while (this.inFlight) await this.settle()
    this.inFlight = operation()
    try {
      await this.inFlight
    } finally {
      this.inFlight = null
    }
  }

  // ---------- switching ----------

  /**
   * Saves the open file with everything in the editor and closes out its history,
   * for a caller about to let go of it.
   * @throws UnsavedEditsError if there are still edits that are not saved
   */
  async finishOpenFile(): Promise<void> {
    let doc: string
    do {
      doc = this.editor.getDoc()
      // Forced, so leaving a file always closes out its history with what is
      // actually on disk rather than leaving the last minute of edits unrecorded.
      await this.saveNext(true)
      // Again if more was typed meanwhile, but not if the save just failed.
    } while (this.hasUnsavedEdits() && this.editor.getDoc() !== doc)
    if (this.hasUnsavedEdits()) throw new UnsavedEditsError()
  }

  /**
   * Saves and closes out the open file without opening another.
   *
   * The half of {@link switchTo} that does not read: a binary file is opened
   * without ever loading its text (#385), but the file being left still has to
   * be saved and have its history closed out.
   * @throws UnsavedEditsError if it cannot be saved, and then it is still open
   */
  async leaveCurrentFile(): Promise<void> {
    await this.finishOpenFile()
    this.currentFile = null
    this.historyHead = null
  }

  /**
   * Saves the open file and opens `filename` instead.
   * @param show puts the contents of `filename` in the editor. Called right as the
   *        file becomes the open one, so that no save finds the old text under the
   *        new name.
   * @throws Error if either fails, and then the open file is still open
   */
  async switchTo(filename: string, show: (contents: string) => void): Promise<void> {
    let src: string
    let known: Known | null
    do {
      await this.finishOpenFile()
      known = this.known
      src = await this.fs.loadFile(filename)
      // Again if something was typed while that loaded, whether or not autosave has
      // saved it already.
    } while (this.hasUnsavedEdits() || this.known !== known)
    this.currentFile = filename
    this.historyHead = null
    this.know(filename, src, true)
    show(src)
  }

  // ---------- deleting and replacing ----------

  /**
   * Deletes `filename`, and closes it if it is open. Stops autosave, and leaves
   * the file open if it cannot be deleted.
   */
  async deleteFile(filename: string): Promise<void> {
    this.stopAutosave()
    await this.exclusively(async () => {
      // Pin what is about to disappear. A file deleted before its first autosave
      // would otherwise have no history at all, and recovering an accidental
      // delete is half of what the history is for (#42). The editor's contents
      // are used rather than the file's, since that is what the student sees.
      if (this.currentFile === filename && this.editor.isEditorLoaded()) {
        try {
          await this.history.record(filename, this.editor.getDoc(), new Date(), {
            force: true,
          })
        } catch {
          // A history is a convenience; never fail the delete over one.
        }
      }

      await this.fs.deleteFile(filename)
      this.letGoOf(filename)
      // The history outlives the file so it can be recovered (#42).
      try {
        await this.history.markDeleted(filename, new Date())
      } catch {
        // A history is a convenience; never fail the delete over one.
      }
    })
  }

  /**
   * Replaces `filename` by what `write` writes to it. If it is open, that stops
   * autosave and closes it, without saving the editor's text over the new one, but
   * it stays open if it cannot be replaced.
   */
  async replaceFile(filename: string, write: () => Promise<void>): Promise<void> {
    // Any other file is in nobody's way, and the open one can be saved meanwhile.
    if (this.currentFile !== filename) {
      await write()
      return
    }
    this.stopAutosave()
    await this.exclusively(async () => {
      await write()
      this.letGoOf(filename)
    })
  }

  /** Closes `filename` if it is open. */
  private letGoOf(filename: string): void {
    if (this.currentFile === filename) this.setCurrentFile(null)
    this.historyHead = null
  }

  // ---------- renaming ----------

  /**
   * Renames `from` to `to`. Follows the open file to its new name, with all its
   * edits saved, and leaves it alone when some other file is the one being
   * renamed. Stops autosave.
   * @throws Error if it fails, and then nothing has changed
   */
  async renameFile(from: string, to: string): Promise<void> {
    this.stopAutosave()
    if (this.currentFile === from) await this.finishOpenFile()
    await this.exclusively(async () => {
      await this.fs.renameFile(from, to)
      // Asked only now: another file can have been opened meanwhile, and the save
      // above can have moved the editor's text to a copy.
      if (this.currentFile === from) this.currentFile = to
      if (this.known?.filename === from) this.known.filename = to
      this.historyHead = null
      try {
        await this.history.rename(from, to)
      } catch {
        // A history is a convenience; never fail the rename over one.
      }
    })
  }
}
