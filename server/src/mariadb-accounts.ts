import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type {
  AccountDetail,
  AccountEntry,
  Deletion,
  EventKind,
  Person,
} from '../../src/fs/admin'
import {
  changeAddress,
  createAccount,
  deleteAccount,
  deletionOf,
  endSessions,
  hasPassword,
  problemsWith,
  renameAccount,
  resetPassword,
  setRole,
  type AccountRole,
} from './accounts'
import type { Auth } from './auth'
import type { Log } from './event-log'
import { PasswordTries } from './password-tries'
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
  private readonly tries = new PasswordTries()

  constructor(
    private readonly sql: SqlPool,
    private readonly auth: Auth,
    private readonly log: Log,
    private readonly pages = UNKNOWN_PAGES,
  ) {}

  isAdministrator(userId: string): Promise<boolean> {
    return this.hasRole(userId, 'administrator')
  }

  private async hasRole(id: string, role: AccountRole): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT 1 FROM ${role}s WHERE user_id = ?`, [id])
    return rows.length > 0
  }

  async hasPassword(id: string, password: string): Promise<boolean> {
    this.tries.begin(id)
    const isRight = await hasPassword(this.auth, id, password)
    if (isRight) this.tries.wasRight(id)
    return isRight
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

  // ---------- changes, which take effect on open pages at once, and go into the log ----------

  async problemsWith(people: Person[]): Promise<(string | null)[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>('SELECT email FROM user')
    return problemsWith(people, rows.map(({ email }) => email as string))
  }

  /** @param chosen the password, or undefined for a new one */
  async create({ name, email }: Person, by: string | undefined, chosen?: string): Promise<string> {
    const { id, password } = await createAccount(this.auth, email, name, chosen)
    await this.log.note({ kind: 'account-made', actorId: by, subjectId: id })
    return password
  }

  async rename(id: string, name: string, by: string | undefined): Promise<void> {
    const before = await this.personOf(id)
    const now = await renameAccount(this.auth, id, name)
    if (before === undefined || now === before.name) return
    await this.log.note(
      { kind: 'account-renamed', actorId: by, subjectId: id, name: now, detail: before.name })
  }

  async changeAddress(
    id: string,
    newOne: string,
    by: string | undefined,
  ): Promise<{ email: string; before: string }> {
    const { email, before } = await changeAddress(this.auth, id, newOne)
    if (email !== before) {
      await this.log.note({ kind: 'changed-address', actorId: by, subjectId: id, detail: before })
    }
    return { email, before }
  }

  /** @param chosen the password, or undefined for a new one */
  async resetPassword(id: string, by: string | undefined, chosen?: string): Promise<string> {
    const password = await resetPassword(this.auth, id, chosen)
    await this.pages.signedOut(id)
    await this.log.note({ kind: 'password-reset', actorId: by, subjectId: id })
    return password
  }

  async setInstructor(id: string, isOne: boolean, by: string | undefined): Promise<void> {
    await this.setRole(id, 'instructor', isOne, by)
  }

  /**
   * Says whether someone may run labs, or administer the server, which only a script does.
   * Whoever may not any more is signed out everywhere, so that a page of theirs gets nothing
   * more to show. But an administrator stays one without running labs, and another one could
   * not sign them out either. The files of students that they have open close at the next
   * check, within half a minute.
   * @returns whether they were signed out
   */
  async setRole(
    id: string,
    role: AccountRole,
    isOne: boolean,
    by: string | undefined,
  ): Promise<boolean> {
    const isSignedOut = !isOne && await this.hasRole(id, role) &&
      (role === 'administrator' || !(await this.isAdministrator(id)))
    // First, so that it is done again the next time if anything fails.
    if (isSignedOut) await this.endSessions(id)
    if (await setRole(this.sql, id, role, isOne)) {
      await this.log.note(
        { kind: `${role}-${isOne ? 'made' : 'ended'}`, actorId: by, subjectId: id })
    }
    return isSignedOut
  }

  async signOut(id: string, by: string | undefined): Promise<void> {
    await this.endSessions(id)
    await this.log.note({ kind: 'signed-out', actorId: by, subjectId: id })
  }

  private async endSessions(id: string): Promise<void> {
    await endSessions(this.auth, id)
    await this.pages.signedOut(id)
  }

  private async personOf(id: string): Promise<Person | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT name, email FROM user WHERE id = ?', [id])
    return rows.at(0) as Person | undefined
  }

  deletionOf(ids: string[]): Promise<Deletion> {
    return deletionOf(this.sql, ids)
  }

  async remove(id: string, by: string | undefined): Promise<void> {
    const person = await this.personOf(id)
    await this.endSessions(id)
    // Asked for first, since nothing leads from an account that is gone to these.
    const [projects] = await this.sql.query<RowDataPacket[]>(
      `SELECT id FROM projects WHERE owner_id = ?
        UNION SELECT project_id FROM project_members WHERE user_id = ?
        UNION SELECT project_id FROM lab_projects JOIN labs ON labs.id = lab_id
               WHERE owner_id = ?`,
      [id, id, id],
    )
    const [labs] = await this.sql.query<RowDataPacket[]>(
      'SELECT name FROM labs WHERE owner_id = ? ORDER BY name', [id])
    const [shared] = await this.sql.query<RowDataPacket[]>(
      `SELECT id, name FROM projects
        WHERE owner_id = ? AND (id IN (SELECT project_id FROM project_links)
          OR id IN (SELECT project_id FROM project_members)
          OR id IN (SELECT project_id FROM lab_projects)) ORDER BY name`,
      [id],
    )
    const isDeleted = await deleteAccount(this.sql, id)
    await Promise.all(projects.map((project) => this.pages.accessChanged(project.id as string)))
    // Someone else can have done it at the same moment.
    if (!isDeleted) return
    for (const { name } of labs) {
      await this.log.note({ kind: 'lab-deleted', actorId: by, name: name as string })
    }
    for (const project of shared) {
      const name = project.name as string
      const [rows] = await this.sql.query<RowDataPacket[]>(
        'SELECT owner_id FROM projects WHERE id = ?', [project.id])
      const heir = rows.at(0)?.owner_id as string | undefined
      await this.log.note(heir === undefined
        ? { kind: 'project-deleted', actorId: by, name }
        : { kind: 'project-passed-on', actorId: by, subjectId: heir, name })
    }
    await this.log.note({ kind: 'account-deleted', actorId: by, name: person?.email })
  }
}
