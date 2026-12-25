// Carrying browser-stored files into an account, the first time someone signs
// in on a machine.
//
// Signing in swaps the file system out (see server-session.ts), so work saved
// in this browser before there was an account stops being listed. Nothing is
// destroyed -- it is still in the browser's own storage -- but "my files are
// gone" is what it looks like, and a student has no way to reach them again.
// So the first sign-in on a machine offers to copy them across.
//
// Copying rather than moving: the local copies stay where they are. If the
// import goes wrong halfway, or the account turns out to be the wrong one,
// nothing has been lost.

import type { Bytes, FS } from '../../fs/fs'
import { FileChangedError, isUserFile } from '../../fs/fs'
import OPFSFileSystem from '../../fs/opfs'
import { isNotSignedIn } from '../../fs/session'
import { isUnreachable } from '../../fs/unreachable'
import { uniqueName } from './unique-name'

/** What an import did, for the message afterwards. */
export interface ImportResult {
  copied: string[]
  /** Files that arrived under a new name because the account had that one. */
  renamed: { from: string; to: string }[]
  /** Files that could not be copied, and why. */
  failed: { name: string; reason: string }[]
}

/**
 * @returns the names of the user's files in this browser's own storage
 *
 * Opens local storage directly rather than through the global backend, which
 * by this point is the server's.
 */
export async function localFileNames(): Promise<string[]> {
  try {
    const local = await OPFSFileSystem.create()
    const files = await local.getFileList()
    return files.filter(isUserFile).map((file) => file.name)
  } catch {
    // No local storage, or nothing in it. Either way there is nothing to offer.
    return []
  }
}

function sameBytes(a: Bytes, b: Bytes): boolean {
  return a.length === b.length && a.every((byte, i) => byte === b[i])
}

/**
 * Saves a browser's file in `target`, under another name if a different file has
 * that one. The server checks that nothing is replaced, since files can be made
 * while an import runs.
 *
 * @returns the name it has there. It may have been there already, from an import
 *          that did not get to the end.
 */
async function copyInto(target: FS, name: string, bytes: Bytes): Promise<string> {
  const taken = new Set<string>()
  for (;;) {
    const candidate = uniqueName(name, taken)
    try {
      // Only if there is no such file, or an empty one.
      await target.saveBytes(candidate, bytes, '')
      return candidate
    } catch (e) {
      if (!(e instanceof FileChangedError)) throw e
    }
    if (sameBytes(bytes, await target.loadBytes(candidate))) return candidate
    taken.add(candidate)
  }
}

/**
 * Copies this browser's files into `target`, renaming any whose name is taken by
 * a different file.
 *
 * @param names the files to copy, from {@link localFileNames}
 * @returns what is there now, under what names, and what could not be copied
 * @throws if the server cannot be reached or the session has ended, since every
 *         other file would fail as well
 */
export async function importLocalFiles(target: FS, names: string[]): Promise<ImportResult> {
  const local = await OPFSFileSystem.create()
  const result: ImportResult = { copied: [], renamed: [], failed: [] }

  for (const name of names) {
    try {
      // As bytes, whatever the file is: a picture is not text (#889).
      const copy = await copyInto(target, name, await local.loadBytes(name))
      result.copied.push(copy)
      if (copy !== name) result.renamed.push({ from: name, to: copy })
    } catch (e) {
      if (isUnreachable(e) || isNotSignedIn(e)) throw e
      result.failed.push({ name, reason: e instanceof Error ? e.message : String(e) })
    }
  }

  return result
}

/**
 * @returns what to tell the student about an import, or null if every file was
 *          copied under its own name
 */
export function describeImport(
  { copied, renamed, failed }: ImportResult,
): { title: string; message: string } | null {
  if (renamed.length === 0 && failed.length === 0) return null

  const paragraphs = [`Copied ${copied.length.toString()} of your files.`]
  if (renamed.length > 0) {
    paragraphs.push(
      'Your account already had these names, so the copies came in as:',
      renamed.map(({ from, to }) => `${from} -> ${to}`).join('\n'),
    )
  }
  if (failed.length > 0) {
    paragraphs.push(
      'These could not be copied. They are still in this browser, where you can ' +
        'see them by signing out:',
      failed.map(({ name, reason }) => `${name}: ${reason}`).join('\n'),
    )
  }
  return {
    title: failed.length > 0 ? 'Some files were not copied' : 'Some copies were renamed',
    message: paragraphs.join('\n\n'),
  }
}
