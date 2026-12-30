// The log of what people did (#920), for administrators. The table `events` in
// server/schema.sql says what an entry has.

import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { EventKind, LogEntry, LogPart, LogPerson, LogQuery } from '../../src/fs/admin'
import { fromSql, toSql } from './sql'
import type { Owned } from './stores'

/** What happened, for the log. Never what is in a file, nor a link. */
export interface LoggedEvent {
  kind: EventKind
  /** The id of who did it, or null if nobody can tell. Without, it was a script on the server. */
  actorId?: string | null
  /** The id of whom it is about, which each kind has always or never. */
  subjectId?: string
  /** What the project, the lab or the person is called now, or an address that is gone. */
  name?: string
  /** What else there is to say, such as what the project was called before. */
  detail?: string
}

/** Where things are noted. */
export interface Log {
  /** Notes something that has been done, which stands also if this fails. */
  note(event: LoggedEvent): Promise<void>

  /** @returns the newest entries of those that `query` asks for */
  list(query: LogQuery): Promise<LogPart>
}

/**
 * Notes what was done with a project or a lab, unless that is gone by now.
 * @param by the id of who did it, if that is not its owner
 */
export async function noteAbout(
  log: Pick<Log, 'note'>,
  owned: Owned | undefined,
  event: Omit<LoggedEvent, 'actorId'>,
  by?: string,
): Promise<void> {
  if (owned === undefined) return
  const { ownerId, name } = owned
  const who = by === undefined ? { actorId: ownerId } : { actorId: by, subjectId: ownerId }
  await log.note({ name, ...event, ...who })
}

/** The kinds that have a name or an address of their subject. That goes when the account does. */
export const NAMES_PEOPLE: EventKind[] =
  ['account-renamed', 'changed-address', 'own-name-changed']

/** How many entries are listed at a time. */
export const PART_LENGTH = 100

const DAY_MS = 24 * 60 * 60 * 1000

/** How long an entry is kept. */
const KEPT_MS = 365 * DAY_MS

export class EventLog implements Log {
  constructor(private readonly sql: SqlPool) {}

  async note({ kind, actorId, subjectId, name, detail }: LoggedEvent): Promise<void> {
    try {
      await this.sql.query(
        `INSERT INTO events (at, kind, actor_id, subject_id, by_script, name, detail)
         VALUES (?, ?, ?, ?, ?, ?, ?)`,
        [toSql(new Date()), kind, actorId, subjectId, actorId === undefined, name, detail])
    } catch (error) {
      console.error(`Could not note "${kind}" of ${actorId ?? (actorId === null ? 'someone' : 'a script')} in the log:`, error)
    }
  }

  async list({ kinds, person, since, before }: LogQuery): Promise<LogPart> {
    const conditions = ['TRUE']
    const values: unknown[] = []
    const only = (condition: string, ...its: unknown[]) => {
      conditions.push(condition)
      values.push(...its)
    }
    if (kinds !== undefined) only('kind IN (?)', kinds)
    if (person !== undefined) only('(actor_id = ? OR subject_id = ?)', person, person)
    if (since !== undefined) only('at >= ?', toSql(new Date(since)))
    if (before !== undefined) {
      const at = toSql(new Date(before.at))
      // Not (at, id) < (?, ?), for which MariaDB does not use the index.
      only('at <= ? AND (at < ? OR events.id < ?)', at, at, before.id)
    }
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT events.id, at, kind, by_script, events.name, detail,
              actor.id AS actorId, actor.name AS actorName, actor.email AS actorEmail,
              subject.id AS subjectId, subject.name AS subjectName, subject.email AS subjectEmail
         FROM events
         LEFT JOIN user AS actor ON actor.id = actor_id
         LEFT JOIN user AS subject ON subject.id = subject_id
        WHERE ${conditions.join(' AND ')}
        ORDER BY at DESC, events.id DESC LIMIT ?`,
      [...values, PART_LENGTH + 1],
    )
    return partOf(rows.map((row): LogEntry => ({
      id: row.id as number,
      at: fromSql(row.at as Date | string),
      kind: row.kind as EventKind,
      actor: row.by_script === 1
        ? 'script'
        : personOf(row.actorId, row.actorName, row.actorEmail),
      subject: personOf(row.subjectId, row.subjectName, row.subjectEmail),
      name: row.name as string | null,
      detail: row.detail as string | null,
    })))
  }

  /** Deletes what is older than a year. */
  async trim(): Promise<void> {
    try {
      await this.sql.query(
        'DELETE FROM events WHERE at < ?', [toSql(new Date(Date.now() - KEPT_MS))])
    } catch (error) {
      console.error('Could not delete old entries of the log:', error)
    }
  }

  /** Does that now, and once a day from then on. */
  keepTrimmed(): void {
    void this.trim()
    setInterval(() => { void this.trim() }, DAY_MS)
  }
}

/** @param entries has one more than are listed if there are more */
export const partOf = (entries: LogEntry[]): LogPart =>
  ({ entries: entries.slice(0, PART_LENGTH), hasMore: entries.length > PART_LENGTH })

const personOf = (id: unknown, name: unknown, email: unknown): LogPerson | null =>
  id === null ? null : { id: id as string, name: name as string, email: email as string }
