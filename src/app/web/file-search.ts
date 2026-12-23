import { isBinaryName, isHiddenName, type FileEntry } from '../../fs/fs'

/**
 * The file drawer's search (#832): which files have some text in their name or
 * their contents.
 */

/** The first line of a file that has the text, split around it. */
export interface LineMatch {
  /** Counted from 1, as the editor does. */
  number: number
  before: string
  found: string
  after: string
}

/** A file the search found. */
export interface FileMatch {
  file: FileEntry
  /** Where its contents have the text, for a file whose name does not. */
  line?: LineMatch
}

/** How much of a line to keep before the match, so that a narrow drawer shows it. */
const MAX_BEFORE = 12
/** And after it: more than fits, but not the megabyte a data file can have. */
const MAX_AFTER = 200

/** @returns true iff there is anything in `text` to look for */
export function isSearch(text: string): boolean {
  return text.trim() !== ''
}

/**
 * @returns true iff a search looks at the contents of the file named `name`. A
 *          binary file has no text, and a hidden one is Scamper's own: a file's
 *          history would match everything the file ever said.
 */
export function hasSearchableContents(name: string): boolean {
  return !isBinaryName(name) && !isHiddenName(name)
}

/**
 * @returns where `text` first appears in `contents`, ignoring case, with the end
 *          exclusive
 */
export function findText(
  contents: string,
  text: string,
): { from: number; to: number } | undefined {
  // N.B., a regular expression rather than comparing lower-cased copies:
  // lower-casing can change a string's length, and with it every position.
  const literal = text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  const match = new RegExp(literal, 'i').exec(contents)
  return match === null
    ? undefined
    : { from: match.index, to: match.index + match[0].length }
}

/** @returns the first line of `contents` that has `text` */
export function findLine(contents: string, text: string): LineMatch | undefined {
  const at = findText(contents, text)
  if (at === undefined) return undefined
  const linesBefore = contents.slice(0, at.from).split(/\r\n?|\n/)
  const before = linesBefore[linesBefore.length - 1].trimStart()
  return {
    number: linesBefore.length,
    before:
      before.length > MAX_BEFORE ? `…${before.slice(-MAX_BEFORE)}` : before,
    found: contents.slice(at.from, at.to),
    after: contents.slice(at.to, at.to + MAX_AFTER).split(/\r|\n/, 1)[0].trimEnd(),
  }
}

/**
 * @param contents the contents of `files`, by name; a file without an entry is
 *        matched by its name alone
 * @returns the files with `text` in their name or contents, in the order given
 */
export function searchFiles(
  files: readonly FileEntry[],
  contents: ReadonlyMap<string, string | null | undefined>,
  text: string,
): FileMatch[] {
  return files.flatMap((file): FileMatch[] => {
    if (findText(file.name, text) !== undefined) return [{ file }]
    const line = findLine(contents.get(file.name) ?? '', text)
    return line === undefined ? [] : [{ file, line }]
  })
}
