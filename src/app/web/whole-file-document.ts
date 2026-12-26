import type * as Y from 'yjs'
import type { Backend } from '../../fs'
import { fingerprint } from '../../fs/fs'
import type { Snapshot } from '../../history'
import { addsNothing } from '../../history/policy'
import { newText } from '../../live/document'
import type { OpenFile } from '../../live/open-file'
import { editTo, normalise } from '../../live/text'
import { saveKeepingBoth } from './keep-both'
import type { Turns } from './turns'
import type { UnsavedEdits } from './unsaved-edits'

export interface SavingOptions {
  /** Autosave interval in milliseconds. */
  autosaveIntervalMs?: number
  /** Called when a save fails so the host can surface the error. */
  onSaveError?: (error: Error) => void
  /** Called when a save worked, or there was nothing left to save. */
  onSaved?: () => void
  /**
   * Called when `filename` was changed somewhere else as well as here, and the
   * text from here is now saved as `copy`. That is the open file from then on.
   */
  onKeptBoth?: (filename: string, copy: string) => void
  /**
   * Whether a save can reach its file system at all. Defaults to always.
   *
   * This is how the offline state pauses autosave (issue #357): the timer keeps
   * running and every tick simply declines, so reconnecting resumes saving on
   * the next tick with no timer to restart. Left as a predicate rather than a
   * `pause()` call because the reason to decline is not the document's to know.
   */
  canSave?: () => boolean
  /** Where edits are kept until they are saved, for files on a server. */
  unsavedEdits?: UnsavedEdits | null
}

const DEFAULT_AUTOSAVE_INTERVAL_MS = 3000

/** How often to save again what changes while it is being pinned. */
const MAX_PIN_ROUNDS = 5

/** What a document knows about its file. */
interface Known {
  /** What the file held when it was last loaded or saved here. */
  contents: string
  /** Whether they were loaded, so that the history may not have them. */
  isLoaded: boolean
  /**
   * Fingerprints of what was sent since without an answer. Losing the connection
   * can lose just the reply, so any of it may be in the file and must not pass for
   * a change that someone else made.
   */
  sent: Set<string>
}

/**
 * An open file that is saved as a whole, every few seconds while it changes. It
 * is also where the file's save history is recorded (see src/history/).
 *
 * A save to the server only ever replaces what was last seen in the file. If it
 * was changed on another computer, the text from here goes to a file of its own,
 * and both are kept (issue #884). Until edits are saved, the browser keeps them
 * too, in case the page does not live to save them (issue #363).
 */
export class WholeFileDocument implements OpenFile {
  readonly text: Y.Text
  readonly access: 'edit' | 'view'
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
  // no reads -- and, on a server-backed history, no request at all. Undefined if
  // it is not known, as after a rename, which src/history/ requires.
  private historyHead: Snapshot | null | undefined
  private phase: 'open' | 'closed' | 'discarded' = 'open'

  /**
   * @param contents what the file has in it
   * @param access with 'view', the file is never written
   * @param turns shared with whatever deletes, renames or replaces files. On OPFS a
   *        save holds a lock on its file, and deleting it then fails (issue #184).
   * @param text what to edit, if it is open already
   * @param prints fingerprints of what the file can have in it, if its contents are
   *        not known. They are '' then.
   */
  constructor(
    filename: string,
    contents: string,
    access: OpenFile['access'],
    backend: Backend,
    turns: Turns,
    options: SavingOptions,
    text = newText(contents),
    prints?: ReadonlySet<string>,
  ) {
    this.filename = filename
    this.text = text
    this.access = access
    this.known = {
      contents,
      isLoaded: prints === undefined,
      sent: new Set(prints),
    }
    this.backend = backend
    this.turns = turns
    this.options = options
    this.autosave = setInterval(() => {
      // The save that is running can be of older text, and the page may be about
      // to close.
      if (turns.areTaken()) this.keepEdits()
      else void this.save(false)
    }, options.autosaveIntervalMs ?? DEFAULT_AUTOSAVE_INTERVAL_MS)
  }

  get name(): string {
    return this.filename
  }

  get state(): OpenFile['state'] {
    if (this.phase === 'discarded' || this.isSaved()) return 'saved'
    return this.canSave() ? 'saving' : 'kept'
  }

  // Not the field itself, which the types take to stay the same during an await.
  private isOpen(): boolean {
    return this.phase === 'open'
  }

  private canSave(): boolean {
    return this.options.canSave?.() ?? true
  }

  /** @returns whether the file has the text from here, as far as is known. */
  private isSaved(): boolean {
    // With a save unanswered, the file may have that text instead.
    if (this.known.sent.size !== 0) return false
    return normalise(this.known.contents) === this.text.toString()
  }

  /** Keeps the edits in the browser, for as long as they are not saved. */
  private keepEdits(): void {
    if (!this.isOpen()) return
    if (this.isSaved()) {
      this.options.unsavedEdits?.drop()
      return
    }
    this.options.unsavedEdits?.keep({
      project: this.backend.project?.id,
      filename: this.filename,
      contents: this.text.toString(),
      seen: [fingerprint(this.known.contents), ...this.known.sent],
    })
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
      this.keepEdits()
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
      if (!this.isOpen() || this.access === 'view') return
      this.keepEdits()
      // Nowhere to write to, so declining is the whole behaviour: an autosave
      // that tried anyway would produce one failed request every few seconds and
      // save nothing for its trouble.
      if (!this.canSave()) return

      const { known, filename } = this
      const contents = this.text.toString()
      const unchanged = this.isSaved()
      try {
        if (!unchanged) await this.write(contents)
      } catch (e) {
        if (e instanceof Error && this.isOpen()) this.options.onSaveError?.(e)
        // A save that failed is not history.
        return
      }
      // Or what was typed while that ran.
      this.keepEdits()
      if (this.isOpen()) this.options.onSaved?.()
      if (!unchanged && this.filename === filename && known.isLoaded) {
        // The page that saved this version may have closed before it could record
        // it, and then keeps it as unsaved until it finds it here (#363).
        await this.record(normalise(known.contents), true, false)
      }
      await this.record(contents, force, unchanged)
    })
  }

  /** Writes `contents` to the file, or to a copy if someone else has changed it. */
  private async write(contents: string): Promise<void> {
    const { known, filename } = this
    known.sent.add(fingerprint(contents))
    const savedAs = await saveKeepingBoth(
      this.backend.fs, filename, contents, known.sent, known.contents)
    this.known = { contents, isLoaded: false, sent: new Set() }
    if (savedAs === filename) return
    this.renamed(savedAs)
    if (this.isOpen()) this.options.onKeptBoth?.(filename, savedAs)
  }

  /**
   * Records the just-saved contents as a snapshot of the file. A history is
   * a convenience, so a failure here is swallowed: the file itself saved, and
   * taking over the screen with an error would cost more than a missing entry.
   * @param unchanged whether the save had nothing to write. There can still be
   *        something to record, since the last edits before a pause are often too
   *        recent for a snapshot when they are saved.
   */
  private async record(
    contents: string,
    force: boolean,
    unchanged: boolean,
  ): Promise<void> {
    const { fs, history } = this.backend
    const { filename, historyHead: knownHead } = this
    try {
      const now = new Date()
      if (unchanged && knownHead) {
        if (addsNothing(knownHead, contents, now, force)) return
        // Someone else's newer version must not be followed by this one.
        if (normalise(await fs.loadFile(filename)) !== contents) return
      }
      const { head } = await history.record(filename, contents, now, {
        force,
        ...(knownHead === undefined ? {} : { knownHead }),
      })
      this.historyHead = head
    } catch {
      // Deliberately ignored; see above.
    }
  }

  async refresh(): Promise<void> {
    if (!this.canSave()) return
    await this.turns.idle()
    if (!this.isOpen() || !this.isSaved()) return
    const { known } = this
    const contents = await this.backend.fs.loadFile(this.filename)
    // The student may have started typing meanwhile, or closed the file.
    if (known !== this.known || !this.isOpen() || !this.isSaved()) return
    if (contents === known.contents) return
    this.known = { contents, isLoaded: true, sent: new Set() }
    this.historyHead = undefined
    editTo(this.text, contents)
  }

  renamed(name: string): void {
    this.filename = name
    this.historyHead = undefined
  }

  close(): void {
    // Also what was kept since the last save, if it has been undone.
    if (this.isOpen() && this.isSaved()) this.options.unsavedEdits?.drop()
    this.end('closed')
  }

  discard(): void {
    if (this.isOpen()) this.options.unsavedEdits?.drop()
    this.end('discarded')
  }

  private end(phase: 'closed' | 'discarded'): void {
    clearInterval(this.autosave)
    this.phase = phase
  }
}
