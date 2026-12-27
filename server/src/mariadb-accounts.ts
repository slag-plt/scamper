import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { AccountDetail, AccountEntry, Deletion, Person } from '../../src/fs/admin'
import {
  changeAddress,
  createAccount,
  deleteAccount,
  deletionOf,
  endSessions,
  problemsWith,
  renameAccount,
  resetPassword,
  setRole,
} from './accounts'
import type { Auth } from './auth'
import type { EventKind } from './event-log'
import { fromSql } from './sql'
import type { Accounts } from './stores'

const SIGNED_IN: EventKind = 'signed-in'

type SqlTime = Date | string | null

/** @returns the later of these times, or null if there is neither */
function latest(...times: SqlTime[]): string | null {
  return times.filter((time) => time !== null).map(fromSql).sort().at(-1) ?? null
}

/** The pages that people have open, which the server tells when someone loses access. */
export interface OpenPages {
  /** Closes those of `userId` whose session has ended. */
  signedOut: (userId: string) => Promise<void>
  /** Closes what someone may not have open any more of a project. */
  accessChanged: (projectId: string) => Promise<void>
}

/** For a script, which the server finds out about by itself, within half a minute. */
const UNKNOWN_PAGES: OpenPages = {
  signedOut: () => Promise.resolve(),
  accessChanged: () => Promise.resolve(),
}

/** The accounts in the database (#920). Those tables are BetterAuth's, and only read here. */
export class MariaDbAccounts implements Accounts {
  constructor(
    private readonly sql: SqlPool,
    private readonly auth: Auth,
    private readonly pages = UNKNOWN_PAGES,
  ) {}

  async isAdministrator(userId: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM administrators WHERE user_id = ?', [userId])
    return rows.length > 0
  }

  list(): Promise<AccountEntry[]> {
    return this.entries()
  }

  async idOf(id: string): Promise<string | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>('SELECT id FROM user WHERE id = ?', [id])
    return rows[0]?.id as string | undefined
  }

  async describe(id: string): Promise<AccountDetail | undefined> {
    const entry = (await this.entries(id)).at(0)
    if (entry === undefined) return undefined
    const [[row]] = await this.sql.query<RowDataPacket[]>(
      `SELECT updatedAt,
              (SELECT COUNT(*) FROM session
                WHERE userId = user.id AND expiresAt > UTC_TIMESTAMP()) AS sessions,
              (SELECT COUNT(*) FROM projects WHERE owner_id = user.id) AS projects,
              (SELECT SUM(LENGTH(contents)) FROM projects
                 JOIN files ON project_id = projects.id WHERE owner_id = user.id) AS size,
              (SELECT COUNT(*) FROM projects
                 JOIN histories ON project_id = projects.id WHERE owner_id = user.id) AS histories,
              (SELECT COUNT(*) FROM projects
                 JOIN histories ON project_id = projects.id
                 JOIN snapshots ON history_id = histories.id
                WHERE owner_id = user.id) AS snapshots
         FROM user WHERE id = ?`,
      [id],
    )
    return {
      ...entry,
      updatedAt: fromSql(row.updatedAt as Date | string),
      sessions: Number(row.sessions),
      projects: Number(row.projects),
      size: Number(row.size),
      histories: Number(row.histories),
      snapshots: Number(row.snapshots),
    }
  }

  /** @returns every account, or only the one with the given `id` */
  private async entries(id: string | null = null): Promise<AccountEntry[]> {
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
        WHERE ? IS NULL OR user.id = ?
        ORDER BY user.createdAt, user.id`,
      [SIGNED_IN, id, id],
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

  // ---------- changes, which take effect on open pages at once ----------

  async problemsWith(people: Person[]): Promise<(string | null)[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>('SELECT email FROM user')
    return problemsWith(people, rows.map(({ email }) => email as string))
  }

  async create({ name, email }: Person): Promise<string> {
    return (await createAccount(this.auth, email, name)).password
  }

  async rename(id: string, name: string): Promise<void> {
    await renameAccount(this.auth, id, name)
  }

  changeAddress(id: string, email: string): Promise<{ email: string; before: string }> {
    return changeAddress(this.auth, id, email)
  }

  async resetPassword(id: string): Promise<string> {
    const password = await resetPassword(this.auth, id)
    await this.pages.signedOut(id)
    return password
  }

  async setInstructor(id: string, isOne: boolean): Promise<void> {
    await setRole(this.auth, this.sql, id, 'instructor', isOne)
    if (!isOne) await this.pages.signedOut(id)
  }

  async signOut(id: string): Promise<void> {
    await endSessions(this.auth, id)
    await this.pages.signedOut(id)
  }

  deletionOf(ids: string[]): Promise<Deletion> {
    return deletionOf(this.sql, ids)
  }

  async remove(id: string): Promise<void> {
    await this.signOut(id)
    // Asked for first, since nothing leads from an account that is gone to these.
    const [projects] = await this.sql.query<RowDataPacket[]>(
      `SELECT id FROM projects WHERE owner_id = ?
        UNION SELECT project_id FROM project_members WHERE user_id = ?
        UNION SELECT project_id FROM lab_projects JOIN labs ON labs.id = lab_id
               WHERE owner_id = ?`,
      [id, id, id],
    )
    await deleteAccount(this.sql, id)
    await Promise.all(projects.map((project) => this.pages.accessChanged(project.id as string)))
  }
}
