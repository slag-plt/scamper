import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { AccountEntry } from '../../src/fs/admin'
import type { EventKind } from './event-log'
import { fromSql } from './sql'
import type { Accounts } from './stores'

const SIGNED_IN: EventKind = 'signed-in'

/**
 * How many files each account has in its projects, and how large they are. LENGTH reads
 * what is in a file, and that is several times faster for all of them in the order in which
 * they are stored than for one project after the other.
 */
const FILES_HELD = `
  SELECT owner_id, COUNT(*) AS files, SUM(LENGTH(contents)) AS bytes
    FROM files IGNORE INDEX (uniq_project_name)
    STRAIGHT_JOIN projects ON projects.id = project_id
   GROUP BY owner_id`

/** The accounts in the database (#920). Those tables are BetterAuth's, and only read here. */
export class MariaDbAccounts implements Accounts {
  constructor(private readonly sql: SqlPool) {}

  async isAdministrator(userId: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM administrators WHERE user_id = ?', [userId])
    return rows.length > 0
  }

  async list(): Promise<AccountEntry[]> {
    // Whoever signed in before there was a log may still have a session. An account that is
    // newer than the log would be in it.
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT user.id, user.name, user.email, user.createdAt,
              EXISTS (SELECT 1 FROM instructors WHERE user_id = user.id) AS isInstructor,
              EXISTS (SELECT 1 FROM administrators WHERE user_id = user.id) AS isAdministrator,
              COALESCE(
                (SELECT at FROM events WHERE actor_id = user.id AND kind = ?
                  ORDER BY at DESC LIMIT 1),
                (SELECT MAX(createdAt) FROM session WHERE userId = user.id)) AS signedInAt,
              user.createdAt > (SELECT MIN(at) FROM events) AS isInLog,
              COALESCE(files, 0) AS files, COALESCE(bytes, 0) AS bytes
         FROM user LEFT JOIN (${FILES_HELD}) AS held ON owner_id = user.id
        ORDER BY user.createdAt, user.id`,
      [SIGNED_IN],
    )
    return rows.map((row) => ({
      id: row.id as string,
      name: row.name as string,
      email: row.email as string,
      isInstructor: row.isInstructor === 1,
      isAdministrator: row.isAdministrator === 1,
      createdAt: fromSql(row.createdAt as Date | string),
      signedInAt: row.signedInAt === null ? null : fromSql(row.signedInAt as Date | string),
      isUnused: row.signedInAt === null && row.isInLog === 1,
      files: Number(row.files),
      bytes: Number(row.bytes),
    }))
  }
}
