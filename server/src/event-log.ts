// The log of what people did (#920), for administrators. The table `events` in
// server/schema.sql says what an entry has.

import type { ResultSetHeader, RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { EventKind, LogEntry, LogPart, LogPerson, LogQuery } from '../../src/fs/admin'
import { fromSql, retrying, toSql } from './sql'
import type { Owned } from './stores'
import { takeTurns } from './turns'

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

const HOUR_MS = 60 * 60 * 1000
const DAY_MS = 24 * HOUR_MS

/**
 * How many entries there are of one person within an hour, before one more of each kind has
 * the last of all that follow. Nobody does that much by hand, but a script could go on until
 * the log is of no use (#997).
 */
export const MANY_ENTRIES = 100

/** How long an entry is kept. */
const KEPT_MS = 365 * DAY_MS

export class EventLog implements Log {
  /** One entry at a time for each person, or those at the same moment would not be counted. */
  private readonly turn = takeTurns()
  /**
   * The ids of the entries that have the last of many, by the kind and the person. No other
   * entry changes, or someone could have the log forget what they did before.
   */
  private readonly last = new Map<string, number>()

  constructor(private readonly sql: SqlPool) {}

  note(event: LoggedEvent): Promise<void> {
    const person = personBehind(event)
    return person === undefined
      ? this.noteNow(event)
      : this.turn(person, () => this.noteNow(event, person))
  }

  /** @param person whose entries are counted, if anyone's are */
  private async noteNow(event: LoggedEvent, person?: string): Promise<void> {
    const { kind, actorId, subjectId, name, detail } = event
    try {
      const isOneOfMany = person !== undefined && await this.hasMany(event, person)
      const which = `${kind} ${person ?? ''}`
      if (isOneOfMany && await this.replace(this.last.get(which), event)) return
      const [{ insertId }] = await this.sql.query<ResultSetHeader>(
        `INSERT INTO events (at, kind, actor_id, subject_id, by_script, name, detail)
         VALUES (?, ?, ?, ?, ?, ?, ?)`,
        [toSql(new Date()), kind, actorId, subjectId, actorId === undefined, name, detail])
      if (isOneOfMany) this.last.set(which, insertId)
    } catch (error) {
      console.error(`Could not note "${kind}" of ${actorId ?? (actorId === null ? 'someone' : 'a script')} in the log:`, error)
    }
  }

  /**
   * @returns whether there are many entries of `person` within the last hour. It never says so
   *          of administrators, who may add a whole class, or delete one.
   */
  private async hasMany({ actorId }: LoggedEvent, person: string): Promise<boolean> {
    const [many] = await this.sql.query<RowDataPacket[]>(
      `SELECT 1 FROM events WHERE at > ? AND ${actorId === null
        ? 'actor_id IS NULL AND subject_id = ?'
        : 'actor_id = ? AND actor_id NOT IN (SELECT user_id FROM administrators)'}
        LIMIT 1 OFFSET ?`,
      [toSql(new Date(Date.now() - HOUR_MS)), person, MANY_ENTRIES - 1],
    )
    return many.length > 0
  }

  /** Has an entry say `event` instead. @returns false if it is not there, or an hour old */
  private async replace(
    id: number | undefined,
    { subjectId, name, detail }: LoggedEvent,
  ): Promise<boolean> {
    if (id === undefined) return false
    const now = new Date()
    const [{ affectedRows }] = await retrying(() => this.sql.query<ResultSetHeader>(
      'UPDATE events SET at = ?, subject_id = ?, name = ?, detail = ? WHERE id = ? AND at > ?',
      [toSql(now), subjectId, name, detail, id, toSql(new Date(now.getTime() - HOUR_MS))],
    ))
    return affectedRows > 0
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

/** @returns the id of who has to do with an entry, or undefined if a script on the server did it */
const personBehind = ({ actorId, subjectId }: LoggedEvent): string | undefined =>
  // If nobody can tell who it was, as with a wrong password, whom it is about.
  actorId === null ? subjectId : actorId

/** @param entries has one more than are listed if there are more */
export const partOf = (entries: LogEntry[]): LogPart =>
  ({ entries: entries.slice(0, PART_LENGTH), hasMore: entries.length > PART_LENGTH })

const personOf = (id: unknown, name: unknown, email: unknown): LogPerson | null =>
  id === null ? null : { id: id as string, name: name as string, email: email as string }
