import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { AccountEntry } from '../../src/fs/admin'
import type { EventKind } from './event-log'
import { fromSql } from './sql'
import type { Accounts } from './stores'

const SIGNED_IN: EventKind = 'signed-in'

type SqlTime = Date | string | null

/** @returns the later of these times, or null if there is neither */
function latest(...times: SqlTime[]): string | null {
  return times.filter((time) => time !== null).map(fromSql).sort().at(-1) ?? null
}

/** The accounts in the database (#920). Those tables are BetterAuth's, and only read here. */
export class MariaDbAccounts implements Accounts {
  constructor(private readonly sql: SqlPool) {}

  async isAdministrator(userId: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM administrators WHERE user_id = ?', [userId])
    return rows.length > 0
  }

  async list(): Promise<AccountEntry[]> {
    // An account that was made after the log began is in it once it signs in. The files are
    // counted by an index, while their sizes would take reading every one of them.
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT user.id, user.name, user.email, user.createdAt,
              EXISTS (SELECT 1 FROM instructors WHERE user_id = user.id) AS isInstructor,
              EXISTS (SELECT 1 FROM administrators WHERE user_id = user.id) AS isAdministrator,
              (SELECT at FROM events WHERE actor_id = user.id AND kind = ?
                ORDER BY at DESC LIMIT 1) AS signedInAt,
              (SELECT MAX(updatedAt) FROM session WHERE userId = user.id) AS prolongedAt,
              user.createdAt > (SELECT MIN(at) FROM events) AS isInLog,
              COALESCE(files, 0) AS files
         FROM user LEFT JOIN (
           SELECT owner_id, COUNT(*) AS files
             FROM projects JOIN files ON project_id = projects.id
            GROUP BY owner_id) AS held ON owner_id = user.id
        ORDER BY user.createdAt, user.id`,
      [SIGNED_IN],
    )
    return rows.map((row) => {
      const activeAt = latest(row.signedInAt as SqlTime, row.prolongedAt as SqlTime)
      return {
        id: row.id as string,
        name: row.name as string,
        email: row.email as string,
        isInstructor: row.isInstructor === 1,
        isAdministrator: row.isAdministrator === 1,
        createdAt: fromSql(row.createdAt as Date | string),
        activeAt,
        isUnused: activeAt === null && row.isInLog === 1,
        files: Number(row.files),
      }
    })
  }
}
