// The text of a file as a shared document holds it (#902). Used by the editor and
// by the server, which have to agree on all of this.

import { diff } from '@codemirror/merge'
import type * as Y from 'yjs'

import { isBinaryName, isHiddenName } from '../fs/fs'

/** What the text of a file is called in its document, which holds nothing else. */
export const TEXT_NAME = 'contents'

/** @returns the text of the file that `document` is of */
export function textIn(document: Y.Doc): Y.Text {
  return document.getText(TEXT_NAME)
}

/** @returns whether the file `name` is edited as a document, if its contents allow it */
export function isDocumentName(name: string): boolean {
  return !isHiddenName(name) && !isBinaryName(name)
}

/** `insert` in place of what is between `from` and `to`. */
export interface Edit {
  from: number
  to: number
  insert: string
}

/**
 * How hard to look for the smallest difference, which without a limit takes
 * minutes for long texts with little in common. With a lower `scanLimit`, a
 * program that is formatted is replaced as a whole, and the cursor is lost.
 */
const DIFF_LIMITS = { scanLimit: 5000, timeout: 100 }

/**
 * Longer parts than this are replaced and not compared. The limits above do not
 * hold for text that repeats itself, and 300,000 characters of it take 15 s.
 */
const MAX_COMPARED = 100_000

/**
 * @returns `contents` as a document can hold it: with one kind of line break, which
 *          an editor counts as one character, and no half of a surrogate pair, which
 *          Yjs cannot send. No edit of such a text makes it anything else, so
 *          this must not depend on where in the text something is.
 */
export function normalise(contents: string): string {
  return contents
    .replace(/\r\n?/g, '\n')
    .replace(/\p{Surrogate}/gu, '\uFFFD')
}

/**
 * @param maxCompared replaces longer parts than this without comparing them
 * @returns what turns `current` into `next`, leaving alone what they have in
 *          common. The positions are those in `current`, in ascending order.
 */
export function editsBetween(
  current: string,
  next: string,
  maxCompared = MAX_COMPARED,
): Edit[] {
  const { start, end } = commonEnds(current, next)
  const [from, to] = [start, current.length - end]
  const insert = next.slice(start, next.length - end)
  if (from === to && insert === '') return []
  if (Math.min(to - from, insert.length) > maxCompared) return [{ from, to, insert }]

  return diff(current.slice(from, to), insert, DIFF_LIMITS).map((change) => ({
    from: from + change.fromA,
    to: from + change.toA,
    insert: insert.slice(change.fromB, change.toB),
  }))
}

/** @returns how many characters `a` and `b` share at the start, and then at the end */
function commonEnds(a: string, b: string): { start: number; end: number } {
  const shorter = Math.min(a.length, b.length)
  let start = 0
  while (start < shorter && a[start] === b[start]) start++
  if (isHighHalf(a[start - 1])) start--

  let end = 0
  while (end < shorter - start && a[a.length - 1 - end] === b[b.length - 1 - end]) end++
  if (isLowHalf(a[a.length - end])) end--
  return { start, end }
}

/** @returns whether `unit` is the first half of a surrogate pair */
export const isHighHalf = (unit: string | undefined) =>
  unit !== undefined && unit >= '\uD800' && unit <= '\uDBFF'

/** @returns whether `unit` is the second half of a surrogate pair */
export const isLowHalf = (unit: string | undefined) =>
  unit !== undefined && unit >= '\uDC00' && unit <= '\uDFFF'

/**
 * Edits `text` until it holds `contents`. What someone else is typing in a part
 * that stays the same is kept, and so are their cursors.
 */
export function editTo(text: Y.Text, contents: string, maxCompared?: number): void {
  // From the end, so that no edit moves the ones still to come.
  const edits = editsBetween(text.toString(), normalise(contents), maxCompared).reverse()
  const apply = () => {
    for (const { from, to, insert } of edits) {
      text.delete(from, to - from)
      text.insert(from, insert)
    }
  }
  if (text.doc === null) apply()
  else text.doc.transact(apply)
}
