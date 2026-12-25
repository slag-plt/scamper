import { folderOf, type FileEntry } from '../../fs/fs'
import { fileOfHistory } from '../../history/flat-file'

/**
 * @returns what is wrong with `name` as the name of a file without its folder,
 *          or null if nothing is
 */
export function problemWithName(name: string): string | null {
  // It would say that the file is in a folder (#570).
  if (name.includes('/')) return 'A file name cannot have a slash (/) in it.'
  if (name === '.' || name === '..') return `A file cannot be called ${name}`
  return null
}

/**
 * @returns whether any of `files` is in the folder called `name`, or in one
 *          inside it. The history of a deleted file does not count: nobody sees it.
 */
export function isFolder(name: string, files: readonly FileEntry[]): boolean {
  return files.some((file) =>
    `${folderOf(file.name)}/`.startsWith(`${name}/`) && fileOfHistory(file.name) === null)
}
