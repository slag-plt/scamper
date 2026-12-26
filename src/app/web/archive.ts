import type * as FS from '../../fs'
import { isBinaryName, isUserFile } from '../../fs/fs'
import { visibleFolders } from './folders'

// Bundles the user's files into a single zip so a student can take their work
// with them (issue #42). Internal dotfiles are left out regardless of whether
// the drawer is currently showing them (#178) -- they are Scamper's state, not
// the student's work. Directories are skipped as well: a file has its folder in
// its name, which puts it in that folder in the zip.
//
// The DOM work of handing the zip to the browser lives at the call site
// (IdeApp.vue); this module stays framework-free and unit-testable.

/**
 * @param what what is in it, such as the name of a project
 * @returns the archive's date-stamped name, e.g. `scamper-lab 3-2026-08-07.zip`
 */
export function archiveFilename(what = 'files', now: Date = new Date()): string {
  const pad = (n: number) => n.toString().padStart(2, '0')
  // Local time, not UTC: the stamp should match the day the student sees on
  // their own clock.
  const date = `${now.getFullYear().toString()}-${pad(now.getMonth() + 1)}-${pad(now.getDate())}`
  return `scamper-${safeFilename(what)}-${date}.zip`
}

/** @returns `name` without what some systems do not take in the name of a file */
export function safeFilename(name: string): string {
  return name.replace(/^\.+|[\p{Cc}\\/:*?"<>|]/gu, '-')
}

/**
 * Builds a zip archive of every user file in `fs`.
 * @returns a promise that resolves to the archive's contents
 * @throws if a listed file cannot be read
 */
export async function buildArchive(fs: FS.t): Promise<Blob> {
  // JSZip is 96KB (28KB gzipped) and exporting is a rare, deliberate action, so
  // it is fetched on first use rather than bundled into the IDE's initial load.
  const { default: JSZip } = await import('jszip')
  const zip = new JSZip()
  const allFiles = await fs.getFileList()
  const entries = allFiles.filter(isUserFile)
  // Also the folders without files.
  for (const folder of visibleFolders(allFiles)) zip.folder(folder)
  for (const entry of entries) {
    try {
      // Bytes for a binary file, text for everything else. JSZip takes either,
      // and reading an image as text would put a broken copy in the archive
      // (#385).
      zip.file(
        entry.name,
        isBinaryName(entry.name)
          ? await fs.loadBytes(entry.name)
          : await fs.loadFile(entry.name),
      )
    } catch (e) {
      // A file can vanish between the listing and the read. Name it, since the
      // underlying error usually doesn't.
      const reason = e instanceof Error ? e.message : String(e)
      throw new Error(`Could not read "${entry.name}": ${reason}`, { cause: e })
    }
  }
  return zip.generateAsync({ type: 'blob', compression: 'DEFLATE' })
}
