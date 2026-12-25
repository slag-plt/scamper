// Checks the files in the database for the administrator: whether the documents of
// those that are edited live still hold their text (#902), and whether the others
// could become one. Changes nothing.

import type { Pool as SqlPool, RowDataPacket } from 'mysql2/promise'

import { isDocumentName } from '../../src/live/text'
import { decode, MAX_NEW_LENGTH, newState, revive } from './documents'

/** How a file can be, and what that means. */
export const CONDITIONS = {
  live: 'edited live, with the same text in their documents',
  behind: 'edited live, and written by something else since; settled when next opened',
  damaged: 'DAMAGED: their documents hold other text, and nothing explains that',
  ready: 'can be edited live',
  altered: 'WOULD CHANGE when they are edited live',
  refused: 'named like text, but too large or not text',
  other: 'pictures, sounds and hidden files',
}

export type Condition = keyof typeof CONDITIONS

/** @returns the ids of the files in each condition */
export async function checkDocuments(sql: SqlPool): Promise<Record<Condition, number[]>> {
  const found: Record<Condition, number[]> = {
    live: [], behind: [], damaged: [], ready: [], altered: [], refused: [], other: [],
  }
  const [files] = await sql.query<RowDataPacket[]>(
    `SELECT id, name, file_id IS NOT NULL AS hasDocument
       FROM files LEFT JOIN documents ON file_id = id ORDER BY id`)
  for (const { id, name, hasDocument } of files as FileRow[]) {
    // One that was renamed to this while it was open is still edited live.
    if (hasDocument === 0 && !isDocumentName(name)) {
      found.other.push(id)
      continue
    }
    // One at a time, since they can be large. In one query, or a file could be saved
    // between reading its text and reading its document.
    const [rows] = await sql.query<RowDataPacket[]>(
      `SELECT contents, state, updated_at > stored_at AS isNewer
         FROM files LEFT JOIN documents ON file_id = id WHERE id = ?`,
      [id],
    )
    // It can have been deleted meanwhile.
    for (const row of rows as Row[]) found[conditionOf(row)].push(id)
  }
  return found
}

interface FileRow {
  id: number
  name: string
  hasDocument: number
}

interface Row {
  contents: Buffer
  /** Null if the file has no document. */
  state: Buffer | null
  isNewer: number | null
}

function conditionOf({ contents, state, isNewer }: Row): Condition {
  if (state === null) {
    const text = decode(contents, MAX_NEW_LENGTH)
    if (text === undefined) return 'refused'
    return revive(newState(text), contents)?.wasBehind === false ? 'ready' : 'altered'
  }
  if (revive(state, contents)?.wasBehind === false) return 'live'
  return isNewer === 1 ? 'behind' : 'damaged'
}
