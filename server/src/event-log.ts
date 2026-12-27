// The log of what people did (#920), for administrators. The table `events` in
// server/schema.sql says what an entry has.

import type { Pool as SqlPool } from 'mysql2/promise'

import { toSql } from './sql'

/** What is noted. */
export type EventKind = 'signed-in'

const DAY_MS = 24 * 60 * 60 * 1000

/** How long an entry is kept. */
const KEPT_MS = 365 * DAY_MS

export class EventLog {
  constructor(private readonly sql: SqlPool) {}

  /** Notes what an account has done, which stands also if this fails. */
  async note(kind: EventKind, actorId: string): Promise<void> {
    try {
      await this.sql.query(
        'INSERT INTO events (at, kind, actor_id) VALUES (?, ?, ?)',
        [toSql(new Date()), kind, actorId])
    } catch (error) {
      console.error(`Could not note "${kind}" of ${actorId} in the log:`, error)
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
