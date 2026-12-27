import type * as FS from '../../fs'
import { isHiddenName } from '../../fs/fs'
import type { OpenFile } from '../../live/open-file'
import type { LiveOptions } from './live-document'
import type { LiveFiles } from './live-files'
import { LocalDocument, type SavingOptions } from './local-document'
import { Turns } from './turns'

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

export interface FileSessionOptions extends LiveOptions, SavingOptions {
  /** Opens files that are edited live, for those of a server. */
  liveFiles?: LiveFiles | null
}

/**
 * Knows which file the IDE has open, and switches, deletes, renames and replaces
 * files around it. Saving the open file is up to its {@link OpenFile}.
 *
 * A file stays open until its edits are saved, whatever is done with it, so that
 * a save that fails costs nothing (issue #886).
 *
 * It depends on nothing but a `Backend`, so it is framework-free and
 * unit-testable without mounting a Vue component.
 */
export class FileSession {
  private readonly backend: FS.Backend
  private readonly options: FileSessionOptions
  // Deleting, renaming and replacing files take turns with the saves, so that no
  // save goes to a file that is gone, or to a name that is about to change.
  private readonly turns = new Turns()
  private document: OpenFile | null = null
  // How many edits were made here, in any file.
  private edits = 0
  // The open file instead, if it has no text, like a picture (#385).
  private binaryFile: string | null = null

  constructor(backend: FS.Backend, options: FileSessionOptions = {}) {
    this.backend = backend
    this.options = options
  }

  /** @returns the open file, or null if none is or it has no text */
  getOpenFile(): OpenFile | null {
    return this.document
  }

  /** @returns the name of the currently open file, or null if none. */
  getCurrentFile(): string | null {
    return this.document?.name ?? this.binaryFile
  }

  // ---------- opening and closing ----------

  /**
   * Saves the open file with everything in the editor and closes out its history,
   * for a caller about to let go of it.
   * @throws UnsavedEditsError if there are still edits that are not saved
   */
  async finishOpenFile(): Promise<void> {
    // Also with no file open: a last save of it can still be on its way, or a
    // rename of the one that is opened next.
    await this.turns.idle()
    if (this.document !== null && !(await this.document.pin())) {
      throw new UnsavedEditsError()
    }
  }

  /**
   * Saves the open file and opens `filename` instead.
   * @param show puts the file in the editor. Called right as it becomes the open one.
   * @throws Error if either fails, and then the open file is still open
   */
  async switchTo(filename: string, show: (file: OpenFile) => void): Promise<void> {
    for (;;) {
      await this.finishOpenFile()
      const { edits } = this
      const next = await this.load(filename)
      // Again if something was typed while that loaded, whether autosave has saved
      // it already, or saved it before it was undone.
      if (edits !== this.edits) {
        next.close()
        continue
      }

      this.document?.close()
      this.binaryFile = null
      this.document = next
      next.text.observe((_, { local }) => {
        if (local) this.edits++
      })
      show(next)
      return
    }
  }

  /** Opens `filename` in whichever way it can be, beside the file that is open. */
  private async load(filename: string): Promise<OpenFile> {
    const { backend, options, turns } = this
    const file = await options.liveFiles?.open(filename, {
      ...options,
      onEnded: (ended) => {
        // Often it was this page that deleted or replaced it.
        void turns.idle().then(() => {
          if (this.document === ended) options.onEnded?.(ended)
        })
      },
    })
    if (typeof file === 'object') return file

    const contents = await backend.fs.loadFile(filename)
    // The connection can have got through while that loaded.
    if (file === 'cut-off' && !options.liveFiles?.isCutOff) return this.load(filename)
    // An internal file is viewable but never written back (#178). These hold
    // Scamper's own state -- a file's saved history above all.
    const isViewOnly = file === 'not-a-document' || isHiddenName(filename)
    const access = file === 'cut-off' ? file : isViewOnly ? 'view' : 'edit'
    return new LocalDocument(filename, contents, access, backend, turns, options)
  }

  /**
   * Saves the open file and has `filename` open instead, whose contents nobody
   * reads or saves here, since they are not text (#385).
   * @throws UnsavedEditsError if the open file cannot be saved. It is still open then.
   */
  async switchToBinary(filename: string): Promise<void> {
    await this.finishOpenFile()
    this.document?.close()
    this.document = null
    this.binaryFile = filename
  }

  /** Closes the open file. What is not saved is lost. */
  discardOpenFile(): void {
    this.document?.discard()
    this.document = null
    this.binaryFile = null
  }

  // ---------- deleting, replacing and renaming ----------

  /**
   * Deletes `filename`, and closes it if it is open. It stays open if it cannot be
   * deleted.
   */
  async deleteFile(filename: string): Promise<void> {
    const { fs, history } = this.backend
    await this.turns.take(async () => {
      // Pin what is about to disappear. A file deleted before its first autosave
      // would otherwise have no history at all, and recovering an accidental
      // delete is half of what the history is for (#42). The editor's contents
      // are used rather than the file's, since that is what the student sees.
      if (this.document?.name === filename) {
        try {
          await history.record(filename, this.document.text.toString(), new Date(), {
            force: true,
          })
        } catch {
          // A history is a convenience; never fail the delete over one.
        }
      }

      await fs.deleteFile(filename)
      if (this.getCurrentFile() === filename) this.discardOpenFile()
      // The history outlives the file so it can be recovered (#42).
      try {
        await history.markDeleted(filename, new Date())
      } catch {
        // A history is a convenience; never fail the delete over one.
      }
    })
  }

  /**
   * Replaces `filename` by what `write` writes to storage. If it is open, that closes
   * it, without saving the editor's text over the new one, but it stays open if it
   * cannot be replaced.
   */
  async replaceFile(
    filename: string,
    write: (storage: FS.t) => Promise<void>,
  ): Promise<void> {
    const { fs } = this.backend
    // Any other file is in nobody's way, and the open one can be saved meanwhile.
    if (this.getCurrentFile() !== filename) {
      await write(fs)
      return
    }
    // What was typed last can still be on its way to the server, which would merge it
    // into the new text.
    await this.document?.settled()
    await this.turns.take(async () => {
      await write(fs)
      if (this.getCurrentFile() === filename) this.discardOpenFile()
    })
  }

  /**
   * Renames `from` to `to`. Follows the open file to its new name, with all its
   * edits saved, and leaves it alone when some other file is the one being
   * renamed.
   * @throws Error if it fails, and then nothing has changed
   */
  async renameFile(from: string, to: string): Promise<void> {
    const { fs, history } = this.backend
    if (this.document?.name === from) await this.finishOpenFile()
    await this.turns.take(async () => {
      await fs.renameFile(from, to)
      // Asked only now: another file can have been opened meanwhile.
      if (this.document?.name === from) this.document.renamed(to)
      if (this.binaryFile === from) this.binaryFile = to
      try {
        await history.rename(from, to)
      } catch {
        // A history is a convenience; never fail the rename over one.
      }
    })
  }
}
