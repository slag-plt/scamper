import type JSZip from 'jszip'
import { isUserFile, type FS } from '../../fs/fs'
import { visibleFolders } from './folders'

// Bundles the user's files into a single zip so a student can take their work
// with them (issue #42). Internal dotfiles are left out regardless of whether
// the drawer is currently showing them (#178) -- they are Scamper's state, not
// the student's work. Directories are skipped as well: a file has its folder in
// its name, which puts it in that folder in the zip.
//
// Handing the zip to the browser is up to `shared/download.ts`; this module stays
// framework-free and unit-testable.

/** Where the files are that go into an archive. */
export type ArchivedFiles = Pick<FS, 'getFileList' | 'loadBytes'>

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

/** As many characters as any system takes, also of those that need the most bytes. */
const MAX_FOLDER_LENGTH = 60

/** What Windows keeps for devices. */
const DEVICE = /^(con|prn|aux|nul|com\d|lpt\d)(?=\.|$)/i

/**
 * @param taken the folders that there are, to which it adds this one
 * @returns a folder's name for the project `name`, which no system takes for another one
 */
export function folderFor(name: string, taken: Set<string>): string {
  const wanted = safeFilename(Array.from(name).slice(0, MAX_FOLDER_LENGTH).join(''))
    // Windows drops these at the end.
    .replace(/[. ]+$/, '-')
    .replace(DEVICE, '$1-')
  let folder = wanted
  // Many systems take "Lab" and "lab" for the same folder, and both ways to write an é.
  const key = () => folder.normalize().toLowerCase()
  for (let n = 2; taken.has(key()); n++) folder = `${wanted} (${n.toString()})`
  taken.add(key())
  return folder
}

/**
 * Builds a zip archive of every user file in `fs`.
 * @returns a promise that resolves to the archive's contents
 * @throws if a listed file cannot be read
 */
export async function buildArchive(fs: ArchivedFiles): Promise<Blob> {
  const zip = await emptyArchive()
  await addFiles(zip, fs)
  return contentsOf(zip)
}

/**
 * Builds a zip archive of several projects, with a folder for each.
 * @param onFile called after each file
 * @throws if a listed file cannot be read
 */
export async function buildArchiveOf(
  projects: readonly { name: string; files: ArchivedFiles }[],
  onFile: () => void,
): Promise<Blob> {
  const zip = await emptyArchive()
  const taken = new Set<string>()
  for (const { name, files } of projects) {
    const folder = folderFor(name, taken)
    // Also if there is nothing in it.
    zip.folder(folder)
    await addFiles(zip, files, `${folder}/`, onFile)
  }
  return contentsOf(zip)
}

async function emptyArchive(): Promise<JSZip> {
  // JSZip is 96KB (28KB gzipped) and exporting is a rare, deliberate action, so
  // it is fetched on first use rather than bundled into the IDE's initial load.
  const { default: Zip } = await import('jszip')
  return new Zip()
}

/** What leads out of the folder that one unpacks an archive in, if a name has it. */
const UPWARDS = /(^|[\\/])\.\.(?=[\\/]|$)/g

const contentsOf = (zip: JSZip): Promise<Blob> =>
  zip.generateAsync({ type: 'blob', compression: 'DEFLATE' })

/** Adds every user file in `fs` to `zip`, one after the other, with `prefix` in its name. */
async function addFiles(
  zip: JSZip,
  fs: ArchivedFiles,
  prefix = '',
  onFile: () => void = () => undefined,
): Promise<void> {
  const nameOf = (name: string) => name.replace(UPWARDS, '$1--')
  const allFiles = await fs.getFileList()
  const entries = allFiles.filter(isUserFile)
  // Also the folders without files.
  for (const folder of visibleFolders(allFiles)) zip.folder(prefix + nameOf(folder))
  for (const entry of entries) {
    let name = nameOf(entry.name)
    // Another file can have that very name.
    while (zip.file(prefix + name) !== null) name = `-${name}`
    try {
      // As bytes, whatever the file is: reading an image as text would put a
      // broken copy in the archive (#385), and so it would with a text that is
      // not in UTF-8, as from an old spreadsheet.
      zip.file(prefix + name, await fs.loadBytes(entry.name))
    } catch (e) {
      // A file can vanish between the listing and the read. Name it, since the
      // underlying error usually doesn't.
      const reason = e instanceof Error ? e.message : String(e)
      throw new Error(`Could not read "${entry.name}": ${reason}`, { cause: e })
    }
    onFile()
  }
}
