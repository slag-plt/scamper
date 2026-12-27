// The notice for everyone (#920), of which there is one at most. Administrators set it, and
// `/health` carries it to the pages.

import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { Notice } from '../../src/fs/notice'
import { fromSql, toSql } from './sql'

export interface Notices {
  /** @returns the one that there is now, or undefined if there is none, or if it has ended */
  current(): Promise<Notice | undefined>

  /**
   * Sets one, in place of the last one.
   * @param endsAt when it ends by itself, or null if it does not
   */
  set(text: string, endsAt: Date | null): Promise<void>

  remove(): Promise<void>
}

export class MariaDbNotices implements Notices {
  constructor(private readonly sql: SqlPool) {}

  async current(): Promise<Notice | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT text, set_at, ends_at FROM notice WHERE ends_at IS NULL OR ends_at > ?',
      [toSql(new Date())])
    return rows.map((row): Notice => ({
      text: row.text as string,
      at: fromSql(row.set_at as Date | string),
      endsAt: row.ends_at === null ? null : fromSql(row.ends_at as Date | string),
    })).at(0)
  }

  async set(text: string, endsAt: Date | null): Promise<void> {
    await this.sql.query(
      'REPLACE INTO notice (id, text, set_at, ends_at) VALUES (1, ?, ?, ?)',
      [text, toSql(new Date()), endsAt && toSql(endsAt)])
  }

  async remove(): Promise<void> {
    await this.sql.query('DELETE FROM notice')
  }
}

export class MemoryNotices implements Notices {
  private notice: Notice | undefined

  current(): Promise<Notice | undefined> {
    const endsAt = this.notice?.endsAt ?? null
    const isOver = endsAt !== null && Date.parse(endsAt) <= Date.now()
    return Promise.resolve(isOver ? undefined : this.notice)
  }

  set(text: string, endsAt: Date | null): Promise<void> {
    const at = new Date().toISOString()
    this.notice = { text, at, endsAt: endsAt?.toISOString() ?? null }
    return Promise.resolve()
  }

  remove(): Promise<void> {
    this.notice = undefined
    return Promise.resolve()
  }
}
