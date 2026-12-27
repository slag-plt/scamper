import type * as Y from 'yjs'
import type { Backend } from '../../fs'
import type { Snapshot } from '../../history'
import { newText } from '../../live/document'
import type { OpenFile } from '../../live/open-file'
import { editTo, normalise } from '../../live/text'
import type { Turns } from './turns'

export interface SavingOptions {
  /** Autosave interval in milliseconds. */
  autosaveIntervalMs?: number
  /** Called when a save fails so the host can surface the error. */
  onSaveError?: (error: Error) => void
  /** Called when a save worked, or there was nothing left to save. */
  onSaved?: () => void
}

const DEFAULT_AUTOSAVE_INTERVAL_MS = 3000

/** How often to save again what changes while it is being pinned. */
const MAX_PIN_ROUNDS = 5

/** What a document knows of its file. Each load and each save makes another. */
interface Known {
  /** What the file held when it was last loaded or saved here. */
  contents: string
  /** Whether that was loaded, so that the history may not have it. */
  isLoaded: boolean
  /** Whether a save runs or has failed since, which can have changed the file. */
  isUnsure?: boolean
}

/**
 * An open file that is not live: one in the browser's storage, or one on the server that
 * can only be looked at here. It is saved as a whole, every few seconds while it
 * changes, and that is also where its save history is recorded (see src/history/).
 */
export class LocalDocument implements OpenFile {
  readonly text: Y.Text
  readonly access: OpenFile['access']
  // Only pages that edit a file live know of each other.
  readonly others = []
  readonly awareness = null
  private filename: string
  private readonly backend: Backend
  private readonly turns: Turns
  private readonly options: SavingOptions
  private readonly autosave: ReturnType<typeof setInterval>
  private known: Known
  // The file's newest snapshot, so a save that adds nothing to its history costs
  // no reads. Undefined if it is not known, as after a rename, which src/history/
  // requires.
  private historyHead: Snapshot | null | undefined
  private hasEnded = false

  /**
   * @param contents what the file has in it
   * @param access unless it is 'edit', the file is never written
   * @param turns shared with whatever deletes, renames or replaces files. On OPFS a
   *        save holds a lock on its file, and deleting it then fails (issue #184).
   */
  constructor(
    filename: string,
    contents: string,
    access: OpenFile['access'],
    backend: Backend,
    turns: Turns,
    options: SavingOptions,
  ) {
    this.filename = filename
    this.text = newText(contents)
    this.access = access
    this.known = { contents, isLoaded: true }
    this.backend = backend
    this.turns = turns
    this.options = options
    this.autosave = setInterval(() => {
      if (!turns.areTaken()) void this.save(false)
    }, options.autosaveIntervalMs ?? DEFAULT_AUTOSAVE_INTERVAL_MS)
  }

  get name(): string {
    return this.filename
  }

  get state(): OpenFile['state'] {
    return !this.isOpen() || this.isSaved() ? 'saved' : 'saving'
  }

  // Not the field itself, which the types take to stay the same during an await.
  private isOpen(): boolean {
    return !this.hasEnded
  }

  private isSaved(): boolean {
    const { contents, isUnsure = false } = this.known
    return !isUnsure && normalise(contents) === this.text.toString()
  }

  settled(): Promise<boolean> {
    return this.saveAll(false)
  }

  // Forced, since the history skips edits within a minute of each other.
  pin(): Promise<boolean> {
    return this.saveAll(true)
  }

  private async saveAll(force: boolean): Promise<boolean> {
    let text: string
    let rounds = 0
    do {
      text = this.text.toString()
      await this.save(force)
      rounds++
      // Again if more was typed meanwhile, but not if the save just failed. Nor on
      // and on, as a program can change the file for as long as it runs, and each
      // round of a pin takes the place of an older version in the history.
    } while (
      this.state !== 'saved' &&
      this.text.toString() !== text &&
      !(force && rounds === MAX_PIN_ROUNDS)
    )
    return this.state === 'saved'
  }

  /**
   * Saves the text if it has changed, and records it.
   * @param force takes a history snapshot even inside the merge window (see
   *        src/history/)
   */
  private async save(force: boolean): Promise<void> {
    await this.turns.take(async () => {
      if (!this.isOpen() || this.access !== 'edit') return
      const { known } = this
      const contents = this.text.toString()
      const unchanged = this.isSaved()
      try {
        if (!unchanged) {
          this.known = { ...known, isUnsure: true }
          await this.backend.fs.saveFile(this.filename, contents)
          this.known = { contents, isLoaded: false }
        }
      } catch (e) {
        if (e instanceof Error && this.isOpen()) this.options.onSaveError?.(e)
        // A save that failed is not history.
        return
      }
      if (this.isOpen()) this.options.onSaved?.()
      if (!unchanged && known.isLoaded) {
        // Such as an upload, which nothing else records.
        await this.record(normalise(known.contents), true)
      }
      // Also if there was nothing to write, since the last edits before a pause are often
      // too recent for a snapshot when they are saved.
      await this.record(contents, force)
    })
  }

  /**
   * Records the just-saved contents as a snapshot of the file. A history is
   * a convenience, so a failure here is swallowed: the file itself saved, and
   * taking over the screen with an error would cost more than a missing entry.
   */
  private async record(contents: string, force: boolean): Promise<void> {
    try {
      const { head } = await this.backend.history.record(
        this.filename, contents, new Date(), { force, knownHead: this.historyHead })
      this.historyHead = head
    } catch {
      // Deliberately ignored; see above.
    }
  }

  async refresh(): Promise<void> {
    await this.turns.idle()
    if (!this.isOpen() || !this.isSaved()) return
    const { known } = this
    const contents = await this.backend.fs.loadFile(this.filename)
    // The student may have started typing meanwhile, or closed the file.
    if (known !== this.known || !this.isOpen() || !this.isSaved()) return
    if (contents === known.contents) return
    this.known = { contents, isLoaded: true }
    this.historyHead = undefined
    editTo(this.text, contents)
  }

  renamed(name: string): void {
    this.filename = name
    this.historyHead = undefined
  }

  close(): void {
    clearInterval(this.autosave)
    this.hasEnded = true
  }

  // Nothing of it is kept anywhere else.
  discard(): void {
    this.close()
  }
}
