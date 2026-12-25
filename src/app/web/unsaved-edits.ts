import type * as FS from '../../fs'
import { fingerprint } from '../../fs/fs'
import type { History } from '../../history'
import { saveKeepingBoth } from './keep-both'
import type { LiveDocument } from './live-document'
import type { LiveFiles } from './live-files'
import { Turns } from './turns'

/**
 * Edits that may not have reached the server, kept in this browser until they
 * have (#363). Then a page that closes, crashes or reloads costs nothing.
 *
 * They are in `localStorage`, since a page that is closing cannot wait for the
 * browser's file storage.
 */

/** The edits that a file has in the editor. */
export interface Edits {
  filename: string
  /** The whole text of the file, with the edits. */
  contents: string
  /** Fingerprints of what the file can have in it if nobody else changed it. */
  seen: string[]
  /** For a file that was edited live, its document and what was not stored of it. */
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
 * has one entry, and never touches those of earlier visits by itself.
 */
export class UnsavedEdits {
  private readonly prefix: string
  private readonly key: string

  /** @param visit tells this visit from the others, and sorts after earlier ones */
  constructor(account: string, visit = Date.now().toString()) {
    this.prefix = `${PREFIX}${account}:`
    this.key = this.prefix + visit
  }

  /** Keeps `edits` in place of what this visit has kept so far. */
  keep(edits: Edits): void {
    try {
      localStorage.setItem(this.key, serialize(edits))
    } catch {
      // No room, or not allowed. They are still in the editor.
    }
  }

  /** Drops what this visit has kept, or an earlier one if its key is given. */
  drop(key = this.key): void {
    try {
      localStorage.removeItem(key)
    } catch {
      // Then nothing could be kept either.
    }
  }

  /** @returns what earlier visits have kept, oldest first */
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

/**
 * Saves `edits` to the server, unless they are there already. If someone else has
 * changed the file meanwhile, they go to a copy.
 * @returns where they were saved, or null if there was no need
 */
export async function bringBack(
  backend: FS.Backend,
  liveFiles: LiveFiles | null,
  { filename, contents, seen, live }: Edits,
): Promise<BroughtBack | null> {
  const { fs, history } = backend
  if (liveFiles !== null && live !== undefined) {
    const file = await liveFiles.connect(filename, live.docId, new Turns(), {})
    // Otherwise there is no such document any more, and the text is all there is.
    if (typeof file !== 'string') return addTo(file, backend, live.update, contents)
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

/** Adds edits to the live document that they were made to, as `bringBack` does. */
async function addTo(
  file: LiveDocument,
  backend: FS.Backend,
  update: Uint8Array,
  contents: string,
): Promise<BroughtBack | null> {
  try {
    const outcome = file.addEarlier(update, contents)
    // To a copy even if somebody has emptied the file, which is a change like any other.
    if (outcome === 'changed') return await save(backend, file.name, contents, [], contents)
    if (file.state !== 'saved' && !(await file.pin())) {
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
    const { snapshots } = await history.index(filename)
    const versions = await Promise.all(
      snapshots.map(({ id }) => history.read(filename, id)),
    )
    return versions.includes(contents)
  } catch {
    return false
  }
}
