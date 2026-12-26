import type { Person, Presence } from '../../src/live/person'
import { TEXT_NAME } from '../../src/live/text'

/** Someone who is signed in. */
export interface User {
  id: string
  name: string
}

/** @returns what others see of `user`, always in the same color */
export function personOf({ id, name }: User): Person {
  let hash = 0
  for (const character of id) {
    hash = (Math.imul(hash, 31) + (character.codePointAt(0) ?? 0)) >>> 0
  }
  // Not only whole degrees: y-codemirror.next takes two cursors of one color for the same,
  // and would leave the name of one on the other.
  const hue = ((hash % 36_000) / 100).toString()
  // Dark enough for white text, whatever the hue.
  return {
    id,
    name,
    color: `oklch(52% 0.14 ${hue})`,
    colorLight: `oklch(60% 0.14 ${hue} / 30%)`,
  }
}

/**
 * @param said what a page of `user` says about itself, which can be anything
 * @returns what everyone else is told: whose page it is, and where their cursor is
 */
export function presenceOf(user: User, said: unknown): Presence {
  const { cursor, edits } = (said ?? {}) as Record<string, unknown>
  const { anchor, head } = (cursor ?? {}) as Record<string, unknown>
  const [from, to] = [placeOf(anchor), placeOf(head)]
  return {
    user: personOf(user),
    cursor: from !== null && to !== null ? { anchor: from, head: to } : null,
    edits: typeof edits === 'number' ? edits : 0,
  }
}

/**
 * @returns a place in the text of a file, as Yjs has it, or null if `said` is none.
 *          Anything else would break the editors of everyone who is told.
 */
function placeOf(said: unknown) {
  const { tname, item } = (said ?? {}) as Record<string, unknown>
  if (tname !== TEXT_NAME) return null
  if (item === null) return { tname, item, assoc: 0 }
  const { client, clock } = (item ?? {}) as Record<string, unknown>
  if (!isCount(client) || !isCount(clock)) return null
  return { tname, item: { client, clock }, assoc: 0 }
}

const isCount = (said: unknown) => Number.isSafeInteger(said) && (said as number) >= 0
