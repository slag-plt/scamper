import { baseName, folderOf, isUserFile, nameIn, type FileEntry } from '../../fs/fs'
import { fileOfHistory } from '../../history/flat-file'

/*
 * The folders of the file drawer (#570). A folder is only a part of the names of
 * its files, so these find out from the files which ones there are.
 */

/** The hidden file that New Folder makes, which keeps a folder that has no other. */
export const FOLDER_FILE = '.folder'

/** A folder, and what the drawer shows in it. */
export interface Folder {
  /** Its full name, or '' for the drawer itself. */
  name: string
  folders: Folder[]
  files: FileEntry[]
}

/** Something in the drawer, by its full name. */
export interface DrawerItem {
  kind: 'file' | 'folder'
  name: string
}

/** @returns whether `name` is in `folder`, or in a folder inside it */
export function isInside(name: string, folder: string): boolean {
  return folder === '' || name.startsWith(`${folder}/`)
}

/** @returns the folders that a file called `name` is in, the innermost first */
export function foldersAround(name: string): string[] {
  const folder = folderOf(name)
  return folder === '' ? [] : [folder, ...foldersAround(folder)]
}

/** @returns whether `file` is only the history of one, which is not in the way of anything */
function isHistory(file: FileEntry): boolean {
  return fileOfHistory(file.name) !== null
}

/** @returns the full names of all folders that `files` are in, sorted */
export function foldersOf(files: readonly FileEntry[]): string[] {
  const names = files.filter((f) => !f.isDirectory).flatMap((f) => foldersAround(f.name))
  return [...new Set(names)].sort((a, b) => a.localeCompare(b))
}

/**
 * @returns the full names of the folders of a student with `files`. One with only
 *          the history of a deleted file is not among them: nobody sees that.
 */
export function visibleFolders(files: readonly FileEntry[]): string[] {
  return foldersOf(files.filter((file) => !isHistory(file)))
}

/** @returns whether a student with `files` has a folder called `name` */
export function isFolder(name: string, files: readonly FileEntry[]): boolean {
  return visibleFolders(files).includes(name)
}

/**
 * @returns the files to move or delete along with `folder`. Those that New Folder
 *          made come last, so that a folder is there for as long as it has others.
 */
export function filesInside(folder: string, files: readonly FileEntry[]): FileEntry[] {
  const inside = files.filter((f) => !f.isDirectory && !isHistory(f) && isInside(f.name, folder))
  return [
    ...inside.filter((f) => !isFolderFile(f.name)),
    ...inside.filter((f) => isFolderFile(f.name)),
  ]
}

/** @returns `files` sorted into `folders`, each in the order given */
export function treeOf(files: readonly FileEntry[], folders: readonly string[]): Folder {
  const inside = (name: string): Folder => ({
    name,
    folders: folders.filter((f) => folderOf(f) === name).map(inside),
    files: files.filter((f) => folderOf(f.name) === name),
  })
  return inside('')
}

/** @returns those of `folders` that `item` can move to, where '' is for none */
export function placesFor(item: DrawerItem, folders: readonly string[]): string[] {
  return ['', ...folders].filter((folder) =>
    folder !== folderOf(item.name) &&
    // A folder does not go into itself.
    (item.kind === 'file' || (folder !== item.name && !isInside(folder, item.name))))
}

/** @returns the new name of the file `name`, once the folder `from` is called `to` */
export function movedWith(name: string, from: string, to: string): string {
  return nameIn(to, name.slice(from.length + 1))
}

/** @returns whether the file `name` is one that New Folder made */
export function isFolderFile(name: string): boolean {
  return baseName(name) === FOLDER_FILE
}

/** @returns the names of what a copy of `files` has: the user's own, and all folders */
export function filesToCopy(files: readonly FileEntry[]): string[] {
  return files
    .filter((file) => isUserFile(file) || isFolderFile(file.name))
    .map((file) => file.name)
}
