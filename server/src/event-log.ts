// The log of what people did (#920), for administrators. The table `events` in
// server/schema.sql says what an entry has.

import type { Pool as SqlPool } from 'mysql2/promise'

import { toSql } from './sql'

/** What is noted. */
export type EventKind = 'signed-in' | 'changed-address' | 'looked-at-project' | 'took-files'

/** What happened, for the log. Never what is in a file, nor a link. */
export interface LoggedEvent {
  kind: EventKind
  /** The id of who did it. Without one, it was a script on the server. */
  actorId?: string
  /** The id of whom it is about, if that is somebody else. */
  subjectId?: string
  /** What the project or lab is called, or the address of an account that is gone. */
  name?: string
  /** What else there is to say, such as what the project was called before. */
  detail?: string
}

/** Where things are noted. */
export interface Log {
  /** Notes something that has been done, which stands also if this fails. */
  note(event: LoggedEvent): Promise<void>
}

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
      console.error(`Could not note "${kind}" of ${actorId ?? 'a script'} in the log:`, error)
    }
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
