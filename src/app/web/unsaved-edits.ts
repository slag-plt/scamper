import type * as FS from '../../fs'
import { fingerprint, NoRoomError } from '../../fs/fs'
import type { History } from '../../history'
import { movedTo, type Moved } from '../../live/messages'
import { saveKeepingBoth } from './keep-both'
import type { LiveDocument } from './live-document'
import { LiveFiles } from './live-files'
import { ifFree, locks } from './locks'

/**
 * Edits that may not have reached the server, kept in this browser until they
 * have (#363). Then a page that closes, crashes or reloads costs nothing.
 *
 * They are in `localStorage`, since a page that is closing cannot wait for the
 * browser's file storage.
 */

/** The edits that a file has in the editor. */
export interface Edits {
  /** The id of the project that has the file. Without one it is the account's Scratch. */
  project?: string
  filename: string
  /** The whole text of the file, with the edits. */
  contents: string
  /** Fingerprints of what the file can have in it if nobody else changed it. */
  seen: string[]
  /** The file's document and what was not stored of it, unless the server refused that. */
  live?: { docId: string; update: Uint8Array }
}

/** Edits from an earlier visit. */
interface EarlierEdits extends Edits {
  key: string
}

// Not `scamper.`, which is for the settings that `files.html` can reset.
const PREFIX = 'scamper-unsaved:'

/**
 * The edits kept for one account. This visit has one file open at a time, so it
 * has one entry, and never touches those of other visits by itself.
 *
 * Several tabs can be open. Each holds a lock with the name of its entry, which the
 * browser frees when the tab is gone, however that came about. So an entry whose
 * lock is free is left over from an earlier visit. A page that is not secure has no
 * locks, and saves the edits of open tabs as well.
 */
export class UnsavedEdits {
  private readonly prefix: string
  private readonly key: string
  /** Lets go of the lock, while this visit has it or waits for it. */
  private letGo: (() => void) | null = null
  /** Whether this visit's edits are kept, as far as it has any that need it. */
  isKeeping = true

  /** @param visit tells this visit from the others, and sorts after earlier ones */
  constructor(account: string, visit = newVisit()) {
    this.prefix = `${PREFIX}${account}:`
    this.key = this.prefix + visit
  }

  /** Has other tabs leave this visit's edits alone, until {@link release}. */
  hold(): void {
    if (this.letGo !== null) return
    const released = new Promise<void>((resolve) => { this.letGo = resolve })
    void locks()?.request(this.key, () => released)
  }

  /** Leaves this visit's edits to whoever is next to look for some. */
  release(): void {
    this.letGo?.()
    this.letGo = null
  }

  /** Keeps `edits` in place of what this visit has kept so far. */
  keep(edits: Edits): void {
    try {
      localStorage.setItem(this.key, serialize(edits))
      this.isKeeping = true
    } catch {
      // No room, or not allowed. They are still in the editor.
      this.isKeeping = false
    }
  }

  /** Drops what this visit has kept, or an earlier one if its key is given. */
  drop(key = this.key): void {
    if (key === this.key) this.isKeeping = true
    try {
      localStorage.removeItem(key)
    } catch {
      // Then nothing could be kept either.
    }
  }

  /**
   * Leaves what this visit has kept so far to {@link forEachEarlier}, as earlier edits.
   * @returns whether all of it is there now, or {@link isKeeping} says that it is not
   */
  setAside(): boolean {
    if (!this.isKeeping) return false
    try {
      const kept = localStorage.getItem(this.key)
      if (kept === null) return true
      // First, as there may be no room for both.
      localStorage.removeItem(this.key)
      try {
        localStorage.setItem(this.prefix + newVisit(), kept)
      } catch {
        localStorage.setItem(this.key, kept)
        this.isKeeping = false
      }
    } catch {
      // Then nothing could be kept either.
      this.isKeeping = false
    }
    return this.isKeeping
  }

  /** @returns what other visits have kept, oldest first */
  earlier(): EarlierEdits[] {
    try {
      return Array.from({ length: localStorage.length }, (_, i) => localStorage.key(i) ?? '')
        .filter((key) => key.startsWith(this.prefix) && key !== this.key)
        .sort()
        .map((key) => ({ ...parse(localStorage.getItem(key) ?? ''), key }))
    } catch {
      return []
    }
  }

  /**
   * Calls `action` with what each visit that is over has kept, oldest first. No
   * other tab does so with the same edits meanwhile.
   * @returns whether there were any
   */
  async forEachEarlier(action: (edits: EarlierEdits) => Promise<void>): Promise<boolean> {
    let hadSome = false
    for (const { key } of this.earlier()) {
      await ifFree(key, async () => {
        // Another tab can have dealt with them since.
        const edits = this.earlier().find((entry) => entry.key === key)
        if (edits === undefined) return
        hadSome = true
        await action(edits)
      })
    }
    return hadSome
  }
}

/** @returns a name for a visit, which sorts by time and is no other tab's */
function newVisit(): string {
  return `${Date.now().toString()}-${Math.random().toString(36).slice(2)}`
}

function serialize({ live, ...edits }: Edits): string {
  if (live === undefined) return JSON.stringify(edits)
  // JSON would have a name for every single byte.
  const update = Array.from(live.update, (byte) => String.fromCharCode(byte)).join('')
  return JSON.stringify({ ...edits, live: { ...live, update: btoa(update) } })
}

function parse(json: string): Edits {
  const { live, ...edits } = JSON.parse(json) as Edits & {
    live?: { docId: string; update: string }
  }
  if (live === undefined) return edits
  const update = Uint8Array.from(atob(live.update), (c) => c.charCodeAt(0))
  return { ...edits, live: { ...live, update } }
}

/** Where edits from an earlier visit were saved. */
export interface BroughtBack {
  /** The file that they were made to, by the name that it has now. */
  filename: string
  /** The file that has them instead, if somebody else has changed that one since. */
  copy: string | null
}

/** The files of a project, and the same as they are edited live. */
interface Opened {
  backend: FS.Backend
  liveFiles: LiveFiles | null
}

/** Where edits from an earlier visit were saved, in one of several projects. */
interface BroughtToProject extends BroughtBack {
  /** The project that has them, or undefined if it is the one that the page shows. */
  project: FS.OpenProject | undefined
  /** Whether that is only Scratch, since their own project cannot be edited any more. */
  isRescued: boolean
}

/**
 * Saves `edits` as {@link bringBack} does, in the project that has their file. If that
 * cannot be edited any more, or has no room, they go to a file in Scratch.
 * @param here the project that the page shows
 */
export async function bringBackToProject(
  here: Opened,
  projects: FS.Projects,
  edits: Edits,
): Promise<BroughtToProject | null> {
  const { project: shown } = here.backend
  const isHere = edits.project === shown?.id ||
    (edits.project === undefined && shown?.isScratch === true)
  const found = isHere
    ? here.backend
    : await (edits.project === undefined ? projects.openScratch() : projects.open(edits.project))

  /** @returns the project of `backend`, unless that is the one that is shown */
  const elsewhere = ({ project }: FS.Backend) =>
    project?.id === shown?.id ? undefined : project

  const rescue = async (): Promise<BroughtToProject> => {
    const scratch = await projects.openScratch()
    // Whatever has the same name there is another file, and has a history of its own.
    const saved = await save(scratch, edits.filename, edits.contents, [])
    return { ...saved, isRescued: true, project: elsewhere(scratch) }
  }
  if (found === undefined || found.project?.role === 'view') return rescue()

  const liveFiles = isHere ? here.liveFiles : liveFilesOf(found)
  try {
    const saved = await bringBack(found, liveFiles, edits)
    if (saved === null) return null
    if (typeof saved === 'string') {
      const project = movedTo(saved) ?? undefined
      return await bringBackToProject(here, projects, { ...edits, project })
    }
    return { ...saved, isRescued: false, project: elsewhere(found) }
  } catch (e) {
    // Which can be the account of someone else.
    if (e instanceof NoRoomError) return await rescue()
    throw e
  } finally {
    if (liveFiles !== here.liveFiles) liveFiles?.close()
  }
}

/** @returns a connection to edit the files of another project than the page shows */
function liveFilesOf(backend: FS.Backend): LiveFiles | null {
  const { serverUrl } = backend
  return serverUrl === undefined ? null : new LiveFiles(serverUrl, backend)
}

/**
 * Saves `edits` to the server, unless they are there already. If someone else has
 * changed the file meanwhile, they go to a copy.
 * @returns where they were saved, or null if there was no need. If their file is in
 *          another project by now, nothing is saved, and it says in which.
 */
export async function bringBack(
  backend: FS.Backend,
  liveFiles: LiveFiles | null,
  { filename, contents, seen, live }: Edits,
): Promise<BroughtBack | Moved | null> {
  const { fs, history } = backend
  if (liveFiles !== null && live !== undefined) {
    const file = await liveFiles.connect(filename, live.docId)
    if (typeof file !== 'string') {
      const saved = await addTo(file, backend, live.update, contents)
      if (saved !== 'ended') return saved
    } else if (file !== 'cut-off' && file !== 'replaced') {
      return file
    }
    // The document is gone, does not take them, or is out of reach. That leaves the text.
  }

  const files = await fs.getFileList()
  const found = files.some((file) => file.name === filename)
    ? await fs.loadFile(filename)
    : null
  if (found === contents) return null
  const isUnchanged = found !== null && seen.includes(fingerprint(found))
  if (!isUnchanged && (await isRecorded(history, filename, contents))) return null
  return save(backend, filename, contents, seen)
}

/**
 * Adds edits to the live document that they were made to, as `bringBack` does.
 * @returns also 'ended' if the server closed it for that, or just then
 */
async function addTo(
  file: LiveDocument,
  backend: FS.Backend,
  update: Uint8Array,
  contents: string,
): Promise<BroughtBack | 'ended' | null> {
  try {
    const outcome = file.addEarlier(update, contents)
    // To a copy even if somebody has emptied the file, which is a change like any other.
    if (outcome === 'changed') return await save(backend, file.name, contents, [], contents)
    if (file.state !== 'saved' && file.access === 'view') {
      // `bringBackToProject` has seen to projects that one can only look at.
      throw new NoRoomError('The account with this project is full.')
    }
    if (file.state !== 'saved' && !(await file.pin())) {
      if (file.hasEnded) return 'ended'
      throw new Error('The server cannot store them at the moment.')
    }
    return outcome === 'there' ? null : { filename: file.name, copy: null }
  } finally {
    file.close()
  }
}

/** Saves `contents` with a version, to a copy unless the file has one of `seen`. */
async function save(
  { fs, history }: FS.Backend,
  filename: string,
  contents: string,
  seen: string[],
  expected?: string,
): Promise<BroughtBack> {
  const name = await saveKeepingBoth(fs, filename, contents, new Set(seen), expected)
  try {
    await history.record(name, contents, new Date(), { force: true })
  } catch {
    // A history is a convenience; the edits are saved.
  }
  return { filename, copy: name === filename ? null : name }
}

/**
 * @returns whether `contents` is a version of `filename` in its history
 *
 * A save made while a page closes often works, but the page does not live to see
 * it. If the student has gone on elsewhere since, that is not a second version.
 */
async function isRecorded(
  history: History,
  filename: string,
  contents: string,
): Promise<boolean> {
  try {
    return await history.has(filename, contents)
  } catch {
    return false
  }
}
