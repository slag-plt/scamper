import type * as FS from '../../fs'
import { fingerprint } from '../../fs/fs'
import type { History } from '../../history'
import { saveKeepingBoth } from './keep-both'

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
      localStorage.setItem(this.key, JSON.stringify(edits))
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
        .map((key) => ({ ...(JSON.parse(localStorage.getItem(key) ?? '') as Edits), key }))
    } catch {
      return []
    }
  }
}

/**
 * Saves `edits` to the server, unless they are there already. If someone else has
 * changed the file meanwhile, they go to a copy.
 * @returns the name of the file they were saved in, or null if there was no need
 */
export async function bringBack(
  fs: FS.t,
  history: History,
  { filename, contents, seen }: Edits,
): Promise<string | null> {
  const files = await fs.getFileList()
  const found = files.some((file) => file.name === filename)
    ? await fs.loadFile(filename)
    : null
  if (found === contents) return null
  const isUnchanged = found !== null && seen.includes(fingerprint(found))
  if (!isUnchanged && (await isRecorded(history, filename, contents))) return null

  const savedAs = await saveKeepingBoth(fs, filename, contents, new Set(seen))
  try {
    await history.record(savedAs, contents, new Date(), { force: true })
  } catch {
    // A history is a convenience; the edits are saved.
  }
  return savedAs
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
