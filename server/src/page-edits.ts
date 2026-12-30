// What a page may do to a document (#902, #978). Yjs takes all that it can read, and some
// of that, which no editor sends, would break the document or the server.

import * as decoding from 'lib0/decoding'
import * as Y from 'yjs'

import { textIn, TEXT_NAME } from '../../src/live/text'
import { MAX_LENGTH, MAX_PARTS } from './documents'

/** The most pages whose edits one update may bring. As a rule it is one. */
const MAX_PAGES = 1000

/**
 * The most that an id or a position may be. The ids of Yjs are below it, and far more than
 * a file can have was typed by then. Beyond 2^53, numbers are not exact, nor read again.
 */
const MAX_NUMBER = 2 ** 32

// How Yjs writes down what a part is, and what else follows.
const [DELETED, TEXT, SKIPPED] = [1, 4, 10]
const [HAS_ORIGIN, HAS_RIGHT_ORIGIN] = [128, 64]

/** A part of a document, which Yjs calls a struct: a piece of text, or where one was. */
type Part = Y.Item | Y.GC | Y.Skip

/** From `clock` on, `len` characters of all that one page has typed. */
interface Range {
  clock: number
  len: number
}

/**
 * @returns whether `document` may take `update`: it holds nothing but text as an
 *          editor has it, and not too much. Anything else would stay in the document
 *          for good, and stop the editor of everyone who opens it.
 * @param mayTypeAs tells whether whoever sends it may bring something new by the page `id`
 */
export function isAllowed(
  document: Y.Doc,
  update: Uint8Array,
  mayTypeAs: (id: number) => boolean = () => true,
): boolean {
  if (!isPlain(update)) return false
  const { structs, ds } = Y.decodeUpdate(update)
  if (!structs.every(isInText)) return false

  const added = new Map<number, Part[]>()
  for (const struct of structs) {
    const { client } = struct.id
    added.set(client, added.get(client) ?? [])
    added.get(client)?.push(struct)
  }
  const isNew = (client: number, parts: Part[]) =>
    parts.some((part) => endOf(part) > Y.getState(document.store, client))
  return (
    [...added.values()].every((parts) => areInOrder(parts.map(rangeOf))) &&
    [...added].every(([client, parts]) => !isNew(client, parts) || mayTypeAs(client)) &&
    [...ds.clients.keys()].every((client) => client < MAX_NUMBER) &&
    [...ds.clients.values()].every(areInOrder) &&
    lengthWith(document, added, ds.clients) <= MAX_LENGTH
  )
}

/**
 * @returns whether `update` is made of nothing but text, what was text, and gaps, and in
 *          not too many parts. This goes by its bytes: Yjs would make objects of all of it,
 *          for which there may be no room.
 */
export function isPlain(update: Uint8Array): boolean {
  const decoder = decoding.createDecoder(update)
  const read = () => decoding.readVarUint(decoder)
  const skip = (count: number) => { for (let i = 0; i < count; i++) read() }
  const skipString = () => { decoding.readVarUint8Array(decoder) }

  // Also those that bring nothing, which Yjs goes through again and again.
  const pages = read()
  if (pages > MAX_PAGES) return false
  let room = MAX_PARTS
  for (let page = 0; page < pages; page++) {
    const parts = read()
    room -= parts
    if (room < 0) return false
    skip(2)
    for (let part = 0; part < parts; part++) {
      const info = decoding.readUint8(decoder)
      if (info === SKIPPED) {
        skip(1)
        continue
      }
      const origins = (info & HAS_ORIGIN ? 1 : 0) + (info & HAS_RIGHT_ORIGIN ? 1 : 0)
      const kind = info & ~(HAS_ORIGIN | HAS_RIGHT_ORIGIN)
      if (kind !== TEXT && kind !== DELETED) return false
      skip(2 * origins)
      if (origins === 0) {
        // Or it is in another part, and not in something that has a name.
        if (read() !== 1) return false
        skipString()
      }
      if (kind === TEXT) skipString()
      else skip(1)
    }
  }

  room = MAX_PARTS
  for (let page = read(); page > 0; page--) {
    skip(1)
    const ranges = read()
    room -= ranges + 1
    if (room < 0) return false
    skip(2 * ranges)
  }
  return true
}

const rangeOf = ({ id, length }: Part): Range => ({ clock: id.clock, len: length })

/** @returns whether `part` of a plain update is in the text, or stands for a gap */
function isInText(part: Part): boolean {
  const { client, clock } = part.id
  if (client >= MAX_NUMBER) return false
  if (!(part instanceof Y.Item)) return true

  const { content, parent, origin, rightOrigin } = part
  // Null for what goes beside something else, which this then also is in.
  if (parent !== null && (parent as unknown) !== TEXT_NAME) return false
  // Yjs fails with a part beside what the same page typed later.
  const isBefore = (id: Y.ID | null) => id === null || (
    id.client < MAX_NUMBER && id.clock < (id.client === client ? clock : MAX_NUMBER))
  if (!isBefore(origin) || !isBefore(rightOrigin)) return false
  return !(content instanceof Y.ContentString && content.str.includes('\r'))
}

/** @returns whether none of `ranges` is empty, or starts before the last has ended */
function areInOrder(ranges: Range[]): boolean {
  let end = 0
  for (const { clock, len } of ranges) {
    if (clock < end || len < 1) return false
    end = clock + len
  }
  return end < MAX_NUMBER
}

/** @returns how long the text of `document` would be with `added`, less what is in `deleted` */
function lengthWith(
  document: Y.Doc,
  added: Map<number, Part[]>,
  deleted: Map<number, Range[]>,
): number {
  const { store } = document
  let length = textIn(document).length
  for (const [client, parts] of added) {
    length += textAmong(parts, [{ clock: Y.getState(store, client), len: MAX_NUMBER }])
  }
  // What is deleted matters only near the limit, and takes a while to find.
  if (length <= MAX_LENGTH) return length

  for (const [client, ranges] of deleted) {
    length -= textAmong(store.clients.get(client) ?? [], ranges)
    length -= textAmong(added.get(client) ?? [], ranges, Y.getState(store, client))
  }
  return length
}

/**
 * @param from the first that counts, whatever the ranges
 * @returns how many characters of `parts` are in `ranges`, which are both in order
 */
function textAmong(parts: Part[], ranges: Range[], from = 0): number {
  let count = 0
  let next = 0
  for (const { clock, len } of ranges) {
    const [start, end] = [Math.max(clock, from), clock + len]
    while (next < parts.length && endOf(parts[next]) <= start) next++
    for (let i = next; i < parts.length && parts[i].id.clock < end; i++) {
      const part = parts[i]
      if (!(part instanceof Y.Item) || part.deleted) continue
      if (!(part.content instanceof Y.ContentString)) continue
      count += Math.max(0, Math.min(endOf(part), end) - Math.max(part.id.clock, start))
    }
  }
  return count
}

const endOf = ({ id, length }: Part) => id.clock + length
