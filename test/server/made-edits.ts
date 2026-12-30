import * as encoding from 'lib0/encoding'

import { TEXT_NAME } from '../../src/live/text'

type Id = [client: number, clock: number]

/** A part of an edit as Yjs sends it, which need not make sense. */
type Part =
  | { is: 'text'; text: string; after?: Id; before?: Id }
  | { is: 'deleted' | 'collected' | 'skipped'; length: number }

const HAS_ORIGIN = 128
const HAS_RIGHT_ORIGIN = 64
const KINDS = { collected: 0, deleted: 1, text: 4, skipped: 10 }

/**
 * @param added what each page has added, as its id, from where on, and the parts
 * @param deleted what is deleted of what each page has typed, as where that starts, and for
 *        how long
 * @returns an edit that no editor would make, as an update of Yjs
 */
export function madeEdit(
  added: [...Id, Part[]][],
  deleted: [client: number, ranges: [number, number][]][] = [],
): Uint8Array {
  const encoder = encoding.createEncoder()
  const write = (...numbers: number[]) => {
    for (const number of numbers) encoding.writeVarUint(encoder, number)
  }
  write(added.length)
  for (const [client, clock, parts] of added) {
    write(parts.length, client, clock)
    for (const part of parts) {
      const [after, before] = part.is === 'text' ? [part.after, part.before] : []
      encoding.writeUint8(encoder,
        KINDS[part.is] | (after ? HAS_ORIGIN : 0) | (before ? HAS_RIGHT_ORIGIN : 0))
      if (after) write(...after)
      if (before) write(...before)
      const isBeside = after !== undefined || before !== undefined
      // In the text by its name, unless it is beside something.
      if ((part.is === 'text' || part.is === 'deleted') && !isBeside) {
        write(1)
        encoding.writeVarString(encoder, TEXT_NAME)
      }
      if (part.is === 'text') encoding.writeVarString(encoder, part.text)
      else write(part.length)
    }
  }
  write(deleted.length)
  for (const [client, ranges] of deleted) {
    write(client, ranges.length)
    for (const range of ranges) write(...range)
  }
  return encoding.toUint8Array(encoder)
}

/**
 * @returns `count` characters before others that are far apart, in a document whose text is
 *          one piece of `client`'s, and longer. Yjs goes through all of them for each.
 */
export const farApart = (client: number, count: number): Uint8Array =>
  madeEdit([[client + 1, 0, Array.from({ length: count }, (_, at) => (
    { is: 'text', text: 'a', before: [client, at + 1] }))]])
