// The durable stores, over the schema in server/schema.sql.
//
// The shape that matters is history: one row per snapshot, so listing which
// files have a history and indexing one file's versions never read a byte of
// file contents. Only `read` selects `contents`, and only for the single
// version being shown. That is the whole reason this replaced a flat file.

import { randomUUID } from 'node:crypto'

import type { RowDataPacket, ResultSetHeader } from 'mysql2'
import type { Pool as SqlPool, PoolConnection } from 'mysql2/promise'

import type { EventKind } from '../../src/fs/admin'
import { isHiddenName, type FileEntry } from '../../src/fs/fs'
import type { Access, Member, ProjectEntry, Role, Sharing } from '../../src/fs/projects'
import { addsNothing, MAX_SNAPSHOTS_ON_SERVER } from '../../src/history/policy'
import type {
  Author,
  HistoryFile,
  HistoryIndex,
  Snapshot,
  SnapshotRef,
} from '../../src/history/history'
import { AccountProjects } from './account-projects'
import type { Auth } from './auth'
import { Documents } from './documents'
import { EventLog } from './event-log'
import { Labs } from './labs'
import { MIN_BYTES, type Usage } from './limits'
import { MariaDbAccounts, type OpenPages } from './mariadb-accounts'
import { MariaDbLabStore, RUNS_LAB } from './mariadb-labs'
import { MariaDbNotices } from './notices'
import { Shares } from './shares'
import {
  DUPLICATE_KEY,
  fromSql,
  isSqlError,
  MAX_TRIES,
  retrying,
  toSql,
  transact,
} from './sql'
import {
  checksum,
  encodeText,
  mayReplace,
  previewOf,
  type Census,
  type DocumentStore,
  type FileStore,
  type HistoryStore,
  type LinkedProject,
  type NewProject,
  type Owned,
  type Projects,
  type RecordOutcome,
  type Refused,
  type SharingStore,
  type StoredDocument,
  type Stores,
  type Transfer,
  type Transfers,
  type Unshared,
} from './stores'

/**
 * @returns `bytes` as a Buffer, for binding as a query parameter.
 *
 * Not optional. mysql2 binds a Buffer as binary but has no case for a plain
 * `Uint8Array`, so it falls through to array handling and stores the *decimal
 * digits* -- `(+ 1 2)` arrives in the column as "40,43,32,49,32,50,41". A view
 * rather than a copy, since the bytes are not modified.
 */
function toBuffer(bytes: Uint8Array): Buffer {
  return Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength)
}

/**
 * @returns `value` as bytes.
 *
 * `files.contents` is a LONGBLOB, which mysql2 hands back as a Buffer. The
 * string branch is for a row written before the column was widened, and for
 * the schema-less paths in tests.
 */
function toBytes(value: unknown): Uint8Array {
  return typeof value === 'string'
    ? new TextEncoder().encode(value)
    : new Uint8Array(value as Buffer)
}

/**
 * @returns true iff the database answers
 *
 * A query rather than a look at the pool's state: a pool holds connections that
 * were fine when they were opened, and the question here is whether one works
 * now. Failure is an answer, not an error -- the health route's whole job is to
 * report it.
 */
export async function ping(sql: SqlPool): Promise<boolean> {
  try {
    await sql.query('SELECT 1')
    return true
  } catch {
    return false
  }
}

/**
 * Counts what is in the database. That takes reading an index of each table, and none of the
 * contents. The size is MariaDB's own estimate.
 */
async function takeCensus(sql: SqlPool): Promise<Census> {
  const dumped: EventKind = 'database-dumped'
  const [[row]] = await sql.query<RowDataPacket[]>(
    `SELECT (SELECT COUNT(*) FROM user) AS accounts,
            (SELECT COUNT(*) FROM files) AS files,
            (SELECT COUNT(*) FROM snapshots) AS versions,
            (SELECT SUM(DATA_LENGTH + INDEX_LENGTH) FROM information_schema.TABLES
              WHERE TABLE_SCHEMA = DATABASE()) AS size,
            (SELECT at FROM events WHERE actor_id IS NULL AND kind = ?
              ORDER BY at DESC LIMIT 1) AS backupAt`,
    [dumped],
  )
  const backupAt = row.backupAt as Date | string | null
  return {
    accounts: Number(row.accounts),
    files: Number(row.files),
    versions: Number(row.versions),
    database: { size: Number(row.size), backupAt: backupAt && fromSql(backupAt) },
  }
}

/**
 * Does `work` in a transaction, which stands unless it answers why not.
 * @returns what `work` answered
 */
async function unlessRefused(
  sql: SqlPool,
  work: (connection: PoolConnection) => Promise<Refused | undefined>,
): Promise<Refused | undefined> {
  let refused: Refused | undefined
  await transact(sql, async (connection) => {
    refused = await work(connection)
    return refused === undefined
  })
  return refused
}

/**
 * @param auth how people sign in, which is also what makes and changes their accounts
 * @param signedOut closes the pages of someone whose sessions have ended
 * @returns the storage of a server whose files are in the database behind `sql`
 */
export function mariaDbStores(
  sql: SqlPool,
  auth: Auth,
  signedOut: OpenPages['signedOut'] = () => Promise.resolve(),
): Stores {
  const projects = new MariaDbProjects(sql)
  const files = new MariaDbFileStore(sql)
  const history = new MariaDbHistoryStore(sql)
  const labStore = new MariaDbLabStore(sql)
  const log = new EventLog(sql)
  const documents = new Documents({
    projects, files, history, labs: labStore, documents: new MariaDbDocumentStore(sql),
  })
  const shares = new Shares(new MariaDbSharingStore(sql), projects, labStore, documents, log)
  const labs = new Labs(labStore, projects, files, documents, log)
  return {
    accounts: new MariaDbAccounts(
      sql, auth, log, { signedOut, accessChanged: (id) => documents.accessChanged(id) }),
    accountProjects: new AccountProjects({ projects, shares, labs, files, documents, log }),
    projects,
    shares,
    labs,
    files,
    history,
    documents,
    log,
    notices: new MariaDbNotices(sql),
    census: () => takeCensus(sql),
    reachable: () => ping(sql),
  }
}

/**
 * The ids of the projects in someone's list. Takes their id twice. Not one query with an
 * OR, which reads all projects there are.
 */
const LISTED = `
  SELECT id FROM projects WHERE owner_id = ?
  UNION SELECT project_id FROM project_members WHERE user_id = ?`

/** Joins to `projects` what someone is a member of. Takes their id. */
const AS_MEMBER = `LEFT JOIN project_members
  ON project_members.project_id = projects.id AND project_members.user_id = ?`

/**
 * What someone may do in one of `projects` with that joined, or NULL for nothing. This alone
 * says so. Those who run its lab (#904) lose nothing by a link to view. Takes their id four
 * times.
 */
const ROLE = `CASE
  WHEN projects.owner_id = ? THEN 'owner'
  WHEN access = 'edit' THEN 'edit'
  WHEN EXISTS (
    SELECT 1 FROM lab_projects JOIN labs ON labs.id = lab_id
     WHERE lab_projects.project_id = projects.id AND ${RUNS_LAB}) THEN 'instructor'
  ELSE access END`

export class MariaDbProjects implements Projects {
  constructor(private readonly sql: SqlPool) {}

  async scratchOf(userId: string): Promise<string> {
    const existing = await this.findScratch(userId)
    if (existing !== undefined) return existing
    // Another request may be making it as well, and then this keeps the other's.
    await this.sql.query(
      `INSERT INTO projects (id, owner_id, name, scratch_of, created_at)
       VALUES (?, ?, 'Scratch', ?, ?) ON DUPLICATE KEY UPDATE id = id`,
      [randomUUID(), userId, userId, toSql(new Date())],
    )
    const made = await this.findScratch(userId)
    if (made === undefined) throw new Error('The Scratch project was deleted at once')
    return made
  }

  private async findScratch(userId: string): Promise<string | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT id FROM projects WHERE scratch_of = ?',
      [userId],
    )
    return rows[0]?.id as string | undefined
  }

  async roleOf(userId: string, projectId: string): Promise<Role | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT ${ROLE} AS role FROM projects ${AS_MEMBER} WHERE projects.id = ?`,
      [userId, userId, userId, userId, userId, projectId],
    )
    return (rows.at(0)?.role ?? undefined) as Role | undefined
  }

  list(userId: string): Promise<ProjectEntry[]> {
    return this.entries(userId, LISTED, [userId, userId])
  }

  async find(userId: string, projectId: string): Promise<ProjectEntry | undefined> {
    const found = await this.entries(userId, 'SELECT id FROM projects WHERE id = ?', [projectId])
    return found.at(0)
  }

  async infoOf(projectId: string): Promise<Owned | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT owner_id AS ownerId, name FROM projects WHERE id = ?', [projectId])
    return rows.at(0) as Owned | undefined
  }

  async usageOf(ownerId: string): Promise<Usage> {
    const sumOf = (table: string, joined: string) =>
      `(SELECT COALESCE(SUM(GREATEST(${table}.size, ${MIN_BYTES})), 0)
          FROM projects ${joined} WHERE owner_id = ?)`
    const [[usage]] = await this.sql.query<RowDataPacket[]>(
      `SELECT (SELECT COUNT(*) FROM projects WHERE owner_id = ?) AS projects,
              ${sumOf('files', 'JOIN files ON files.project_id = projects.id')} +
              ${sumOf('documents',
                `JOIN files ON files.project_id = projects.id
                 JOIN documents ON file_id = files.id`)} +
              ${sumOf('snapshots',
                `JOIN histories ON histories.project_id = projects.id
                 JOIN snapshots ON history_id = histories.id`)} AS bytes`,
      [ownerId, ownerId, ownerId, ownerId],
    )
    return { projects: Number(usage.projects), bytes: Number(usage.bytes) }
  }

  /** @returns those of the projects that `ids` selects that `userId` has a part in */
  private async entries(
    userId: string,
    ids: string,
    values: string[],
  ): Promise<ProjectEntry[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT projects.id, projects.name, user.name AS owner, ${ROLE} AS role,
              scratch_of IS NOT NULL AS isScratch,
              archived_projects.project_id IS NOT NULL AS isArchived,
              GREATEST(created_at, COALESCE(
                (SELECT MAX(updated_at) FROM files WHERE project_id = projects.id),
                created_at)) AS changedAt
         FROM (${ids}) AS asked JOIN projects ON projects.id = asked.id
         JOIN user ON user.id = owner_id ${AS_MEMBER}
         LEFT JOIN archived_projects
           ON archived_projects.project_id = projects.id AND archived_projects.user_id = ?
       HAVING role IS NOT NULL
        ORDER BY changedAt DESC, projects.id`,
      [userId, userId, userId, userId, ...values, userId, userId],
    )
    if (rows.length === 0) return []

    const [members] = await this.sql.query<RowDataPacket[]>(
      `SELECT project_id, user.name FROM project_members JOIN user ON user.id = user_id
        WHERE project_id IN (?) AND user_id <> ? ORDER BY joined_at, user.id`,
      [rows.map(({ id }) => id as string), userId],
    )
    // Once, and not for each project, or thousands of them would take seconds (#987).
    const others = new Map(rows.map(({ id }) => [id as string, [] as string[]]))
    for (const each of members) others.get(each.project_id as string)?.push(each.name as string)
    return rows.map((row) => ({
      id: row.id as string,
      name: row.name as string,
      owner: row.owner as string,
      role: row.role as Role,
      others: [
        ...(row.role === 'owner' ? [] : [row.owner as string]),
        ...others.get(row.id as string) ?? [],
      ],
      isScratch: row.isScratch === 1,
      isArchived: row.isArchived === 1,
      changedAt: fromSql(row.changedAt as Date | string),
    }))
  }

  create({ id, ownerId, name, labId }: NewProject, files?: Transfers) {
    return unlessRefused(this.sql, async (connection) => {
      // One time for all of it, so that what is saved later is newer.
      const now = toSql(new Date())
      await connection.query(
        'INSERT INTO projects (id, owner_id, name, created_at) VALUES (?, ?, ?, ?)',
        [id, ownerId, name, now],
      )
      if (labId !== undefined) {
        await connection.query(
          `INSERT INTO lab_projects (project_id, lab_id, started_by, started_at)
           VALUES (?, ?, ?, ?)`,
          [id, labId, ownerId, now],
        )
      }
      return files && transfer(connection, id, files, now)
    })
  }

  addFiles(projectId: string, files: Transfers) {
    return unlessRefused(this.sql, (connection) =>
      transfer(connection, projectId, files, toSql(new Date())))
  }

  async rename(projectId: string, name: string): Promise<boolean> {
    const [result] = await this.sql.query<ResultSetHeader>(
      'UPDATE projects SET name = ? WHERE id = ? AND scratch_of IS NULL',
      [name, projectId],
    )
    return result.affectedRows > 0
  }

  async setArchived(
    userId: string,
    projectId: string,
    isArchived: boolean,
  ): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT 1 FROM (${LISTED}) AS listed JOIN projects ON projects.id = listed.id
        WHERE projects.id = ? AND scratch_of IS NULL`,
      [userId, userId, projectId],
    )
    if (rows.length === 0) return false
    await this.sql.query(
      isArchived
        // Which also ignores that the project was deleted just now.
        ? 'INSERT IGNORE INTO archived_projects (user_id, project_id) VALUES (?, ?)'
        : 'DELETE FROM archived_projects WHERE user_id = ? AND project_id = ?',
      [userId, projectId],
    )
    return true
  }

  async remove(projectId: string): Promise<boolean> {
    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        `DELETE FROM projects WHERE id = ? AND scratch_of IS NULL
            AND NOT EXISTS (SELECT 1 FROM project_members WHERE project_id = ?)`,
        [projectId, projectId],
      ),
    )
    return result.affectedRows > 0
  }
}

export class MariaDbSharingStore implements SharingStore {
  constructor(private readonly sql: SqlPool) {}

  async sharingOf(projectId: string): Promise<Sharing> {
    const [links] = await this.sql.query<RowDataPacket[]>(
      'SELECT access, token FROM project_links WHERE project_id = ?',
      [projectId],
    )
    const [members] = await this.sql.query<RowDataPacket[]>(
      `SELECT user.id, user.name, access FROM project_members
         JOIN user ON user.id = user_id
        WHERE project_id = ? ORDER BY joined_at, user.id`,
      [projectId],
    )
    return {
      links: Object.fromEntries(
        links.map(({ access, token }) => [access as Access, token as string])),
      members: members.map((member) => ({ ...member }) as Member),
    }
  }

  async addLink(
    projectId: string,
    access: Access,
    token: string,
  ): Promise<string | undefined> {
    const [links] = await retrying(() =>
      this.sql.query<RowDataPacket[]>(
        `INSERT INTO project_links (project_id, access, token)
         SELECT id, ?, ? FROM projects WHERE id = ? AND scratch_of IS NULL
         ON DUPLICATE KEY UPDATE project_links.token = project_links.token
         RETURNING token`,
        [access, token, projectId],
      ),
    )
    return links.at(0)?.token as string | undefined
  }

  async removeLink(projectId: string, access: Access): Promise<boolean> {
    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        'DELETE FROM project_links WHERE project_id = ? AND access = ?', [projectId, access]),
    )
    return result.affectedRows > 0
  }

  async remove(projectId: string, userId?: string): Promise<Unshared> {
    return transact(this.sql, async (connection) => {
      // The links first, as `join` reads them before it adds a member. The other way
      // round, each could wait for the other.
      const [links] = await connection.query<RowDataPacket[]>(
        'DELETE FROM project_links WHERE project_id = ? RETURNING access', [projectId])
      const [members] = await connection.query<RowDataPacket[]>(
        `DELETE FROM project_members WHERE project_id = ? AND (? IS NULL OR user_id = ?)
         RETURNING user_id`,
        [projectId, userId ?? null, userId ?? null],
      )
      return {
        links: links.map(({ access }) => access as Access),
        members: members.map(({ user_id }) => user_id as string),
      }
    })
  }

  async linked(token: string): Promise<LinkedProject | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT projects.id, projects.name, user.name AS owner, access
         FROM project_links JOIN projects ON projects.id = project_id
              JOIN user ON user.id = owner_id
        WHERE token = ?`,
      [token],
    )
    return rows.at(0) as LinkedProject | undefined
  }

  join(userId: string, token: string): Promise<Access | undefined> {
    return transact(this.sql, async (connection) => {
      // If another tab follows the link meanwhile, this starts again and finds that.
      const [before] = await connection.query<RowDataPacket[]>(
        `SELECT project_members.access FROM project_members JOIN project_links USING (project_id)
          WHERE token = ? AND user_id = ?`,
        [token, userId],
      )
      const [now] = await connection.query<RowDataPacket[]>(
        `INSERT INTO project_members (project_id, user_id, access, joined_at)
         SELECT id, ?, access, ? FROM project_links JOIN projects ON id = project_id
          WHERE token = ? AND owner_id <> ?
         ON DUPLICATE KEY UPDATE project_members.access =
           IF(project_members.access = 'edit', 'edit', VALUES(access))
         RETURNING access`,
        [userId, toSql(new Date()), token, userId],
      )
      await connection.query(
        `DELETE archived_projects FROM archived_projects JOIN project_links USING (project_id)
          WHERE token = ? AND user_id = ?`,
        [token, userId],
      )
      const access = now.at(0)?.access as Access | undefined
      return access === before.at(0)?.access ? undefined : access
    })
  }

  async leave(userId: string, projectId: string): Promise<boolean> {
    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        'DELETE FROM project_members WHERE user_id = ? AND project_id = ?',
        [userId, projectId],
      ),
    )
    return result.affectedRows > 0
  }
}

export class MariaDbFileStore implements FileStore {
  constructor(private readonly sql: SqlPool) {}

  async list(projectId: string): Promise<FileEntry[]> {
    // Only how each file begins, in a column of its own: the database would read all of the
    // contents to cut that off (#988).
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT name, preview FROM files WHERE project_id = ? ORDER BY name',
      [projectId],
    )
    return rows.map((row) => ({
      name: row.name as string,
      preview: previewOf(row.name as string, toBytes(row.preview)),
      isDirectory: false,
    }))
  }

  async names(projectId: string): Promise<string[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT name FROM files WHERE project_id = ? ORDER BY name', [projectId])
    return rows.map(({ name }) => name as string)
  }

  async read(projectId: string, name: string): Promise<Uint8Array | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT contents FROM files WHERE project_id = ? AND name = ?',
      [projectId, name],
    )
    return rows.length === 0 ? undefined : toBytes(rows[0].contents)
  }

  async sizeOf(projectId: string, names: string[]): Promise<number> {
    if (names.length === 0) return 0
    const [[{ size }]] = await this.sql.query<RowDataPacket[]>(
      'SELECT SUM(size) AS size FROM files WHERE project_id = ? AND name IN (?)',
      [projectId, names],
    )
    return Number(size ?? 0)
  }

  async write(
    projectId: string,
    name: string,
    contents: Uint8Array,
    expected?: string,
  ): Promise<boolean> {
    if (expected === undefined) {
      // The unique key on (project_id, name) makes this "create or replace".
      await retrying(() =>
        this.sql.query(
          `INSERT INTO files (project_id, name, contents, updated_at) VALUES (?, ?, ?, ?)
           ON DUPLICATE KEY UPDATE contents = VALUES(contents), updated_at = VALUES(updated_at)`,
          [projectId, name, toBuffer(contents), toSql(new Date())],
        ),
      )
      return true
    }

    // Only a row that exists is ever locked. Locking one that does not locks the
    // gap where it would go, which several saves can do at once, and then none of
    // them can create its file (#901).
    for (let tries = 1; tries <= MAX_TRIES; tries++) {
      const saved = (await this.exists(projectId, name))
        ? await this.replace(projectId, name, contents, expected)
        : await this.create(projectId, name, contents)
      if (saved !== 'overtaken') return saved
    }
    throw new Error(`${name} came or went each time that it was to be saved`)
  }

  async exists(projectId: string, name: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM files WHERE project_id = ? AND name = ?',
      [projectId, name],
    )
    return rows.length > 0
  }

  /** @returns true, or 'overtaken' if there is a file `name` by now */
  private async create(
    projectId: string,
    name: string,
    contents: Uint8Array,
  ): Promise<true | 'overtaken'> {
    try {
      await retrying(() =>
        this.sql.query(
          'INSERT INTO files (project_id, name, contents, updated_at) VALUES (?, ?, ?, ?)',
          [projectId, name, toBuffer(contents), toSql(new Date())],
        ),
      )
      return true
    } catch (error) {
      // Not INSERT IGNORE, which also ignores a name that is too long.
      if (isSqlError(error, DUPLICATE_KEY)) return 'overtaken'
      throw error
    }
  }

  /**
   * @returns whether `name` held what was expected and was replaced, or
   *          'overtaken' if there is no such file by now
   */
  private replace(
    projectId: string,
    name: string,
    contents: Uint8Array,
    expected: string,
  ): Promise<boolean | 'overtaken'> {
    return transact<boolean | 'overtaken'>(this.sql, async (connection) => {
      // FOR UPDATE keeps the row as it is until the write below, so that of
      // two saves that expect the same text, the second sees the first's.
      const [rows] = await connection.query<RowDataPacket[]>(
        'SELECT id, contents FROM files WHERE project_id = ? AND name = ? FOR UPDATE',
        [projectId, name],
      )
      if (rows.length === 0) return 'overtaken'
      if (!mayReplace(toBytes(rows[0].contents), expected)) return false
      await connection.query(
        'UPDATE files SET contents = ?, updated_at = ? WHERE id = ?',
        [toBuffer(contents), toSql(new Date()), rows[0].id],
      )
      return true
    })
  }

  async remove(projectId: string, name: string, now: Date): Promise<boolean> {
    return transact(this.sql, async (connection) => {
      const [result] = await connection.query<ResultSetHeader>(
        'DELETE FROM files WHERE project_id = ? AND name = ?',
        [projectId, name],
      )
      if (result.affectedRows === 0) return false
      await markDeleted(connection, projectId, name, now)
      return true
    })
  }

  async rename(projectId: string, from: string, to: string): Promise<boolean> {
    // Delete-then-rename in one transaction: overwriting `to` and moving
    // `from` onto it must not be separately observable, or an interruption
    // leaves the user with two copies or none.
    return transact(this.sql, async (connection) => {
      await connection.query('DELETE FROM files WHERE project_id = ? AND name = ?', [
        projectId,
        to,
      ])
      const [result] = await connection.query<ResultSetHeader>(
        'UPDATE files SET name = ? WHERE project_id = ? AND name = ?',
        [to, projectId, from],
      )
      // If there was no `from` to move, the delete above must not stand --
      // otherwise renaming a file that is already gone destroys whatever
      // happened to be sitting at the destination.
      if (result.affectedRows === 0) return false
      await moveHistory(connection, projectId, from, to)
      return true
    })
  }
}

/** Copies or moves files into the project `to`, as `Projects.addFiles` describes. */
async function transfer(
  connection: PoolConnection,
  to: string,
  { from, files }: Transfers,
  now: string,
): Promise<Refused | undefined> {
  for (const file of files) {
    const refused = await transferOne(connection, from, to, file, now)
    if (refused !== undefined) return refused
  }
  return undefined
}

async function transferOne(
  connection: PoolConnection,
  from: string,
  to: string,
  file: Transfer,
  now: string,
): Promise<Refused | undefined> {
  try {
    const wasThere = await (file.isMoved ? moveOne : copyOne)(connection, from, to, file, now)
    return wasThere ? undefined : { missing: file.name }
  } catch (error) {
    if (isSqlError(error, DUPLICATE_KEY)) return { taken: file.as }
    throw error
  }
}

/** @returns whether there was such a file in the project `from` */
async function moveOne(
  connection: PoolConnection,
  from: string,
  to: string,
  { name, as }: Transfer,
): Promise<boolean> {
  const [result] = await connection.query<ResultSetHeader>(
    'UPDATE files SET project_id = ?, name = ? WHERE project_id = ? AND name = ?',
    [to, as, from, name],
  )
  if (result.affectedRows === 0) return false
  await connection.query(
    `UPDATE histories SET project_id = ?, filename = ?
      WHERE project_id = ? AND filename = ?`,
    [to, as, from, name],
  )
  return true
}

/** @returns whether there was such a file in the project `from` */
async function copyOne(
  connection: PoolConnection,
  from: string,
  to: string,
  { name, as }: Transfer,
  now: string,
): Promise<boolean> {
  // Not with one INSERT ... SELECT, which locks what it reads: copies at the same moment
  // would wait for each other, and now and then fail (#904).
  const [rows] = await connection.query<RowDataPacket[]>(
    'SELECT contents FROM files WHERE project_id = ? AND name = ?',
    [from, name],
  )
  if (rows.length === 0) return false
  // `execute` sends the bytes as they are, and `query` as text of twice the size.
  await connection.execute(
    'INSERT INTO files (project_id, name, contents, updated_at) VALUES (?, ?, ?, ?)',
    [to, as, rows[0].contents, now],
  )
  return true
}

export class MariaDbDocumentStore implements DocumentStore {
  constructor(private readonly sql: SqlPool) {}

  async idOf(projectId: string, name: string): Promise<string | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT doc_id FROM documents JOIN files ON files.id = file_id
        WHERE project_id = ? AND name = ?`,
      [projectId, name],
    )
    return rows.length === 0 ? undefined : (rows[0].doc_id as string)
  }

  async projectOf(id: string): Promise<string | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT project_id FROM documents JOIN files ON files.id = file_id
        WHERE doc_id = ?`,
      [id],
    )
    return rows.length === 0 ? undefined : (rows[0].project_id as string)
  }

  async read(id: string): Promise<StoredDocument | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT project_id, name, contents, state FROM documents
         JOIN files ON files.id = file_id WHERE doc_id = ?`,
      [id],
    )
    return rows.length === 0
      ? undefined
      : {
          projectId: rows[0].project_id as string,
          name: rows[0].name as string,
          contents: toBytes(rows[0].contents),
          state: toBytes(rows[0].state),
        }
  }

  async create(
    projectId: string,
    name: string,
    id: string,
    state: Uint8Array,
  ): Promise<string | undefined> {
    try {
      await retrying(() =>
        this.sql.execute(
          `INSERT INTO documents (file_id, doc_id, state, stored_at)
           SELECT id, ?, ?, ? FROM files WHERE project_id = ? AND name = ?`,
          [id, toBuffer(state), toSql(new Date()), projectId, name],
        ),
      )
    } catch (error) {
      if (!isSqlError(error, DUPLICATE_KEY)) throw error
    }
    return this.idOf(projectId, name)
  }

  async save(
    id: string,
    contents: Uint8Array,
    state: Uint8Array,
    expected: string,
    newId = id,
  ): Promise<boolean> {
    const now = toSql(new Date())
    // One statement, so that it happens as a whole. And not an insert, so that it
    // cannot bring back a file that was deleted. Prepared, or the bytes would be
    // sent as twice as much text.
    const [result] = await retrying(() =>
      this.sql.execute<ResultSetHeader>(
        `UPDATE files JOIN documents ON file_id = files.id
            SET contents = ?, updated_at = ?, doc_id = ?, state = ?, stored_at = ?
          WHERE doc_id = ? AND SHA2(contents, 256) = ?`,
        [toBuffer(contents), now, newId, toBuffer(state), now, id, expected],
      ),
    )
    return result.affectedRows > 0
  }

  async drop(id: string): Promise<void> {
    await retrying(() => this.sql.query('DELETE FROM documents WHERE doc_id = ?', [id]))
  }
}

// ---------- history, also as a part of what is done to a file ----------

/** What a query can be sent to: the pool, or the connection of a transaction. */
type Sql = SqlPool | PoolConnection

/** @returns the history row for `filename`, or null if there is none yet. */
async function findHistory(
  sql: Sql,
  projectId: string,
  filename: string,
): Promise<{ id: number; deletedAt: Date | string | null } | null> {
  const [rows] = await sql.query<RowDataPacket[]>(
    'SELECT id, deleted_at FROM histories WHERE project_id = ? AND filename = ?',
    [projectId, filename],
  )
  return rows.length === 0
    ? null
    : {
        id: rows[0].id as number,
        deletedAt: rows[0].deleted_at as Date | string | null,
      }
}

/** @returns the newest snapshot, with contents, or null if there are none. */
async function headOf(
  connection: PoolConnection,
  historyId: number,
): Promise<Snapshot | null> {
  const [rows] = await connection.query<RowDataPacket[]>(
    `SELECT id, taken_at, contents FROM snapshots WHERE history_id = ?
      ORDER BY taken_at DESC, id DESC LIMIT 1`,
    [historyId],
  )
  if (rows.length === 0) return null
  return {
    id: String(rows[0].id),
    time: fromSql(rows[0].taken_at as Date | string),
    contents: rows[0].contents as string,
  }
}

/**
 * Adds `contents` to a history, unless that adds nothing.
 * @returns 'overtaken' if the history is gone by now
 */
async function addSnapshot(
  connection: PoolConnection,
  historyId: number,
  contents: string,
  now: Date,
  force: boolean,
  authors: string[],
): Promise<RecordOutcome | 'overtaken'> {
  // A save that adds nothing clears a deletion mark too: the file is plainly
  // back, and nothing else would clear it. Being first, this also locks the
  // history, so that of two saves at once the second sees the first's snapshot.
  const [result] = await connection.query<ResultSetHeader>(
    'UPDATE histories SET deleted_at = NULL WHERE id = ?',
    [historyId],
  )
  if (result.affectedRows === 0) return 'overtaken'

  const head = await headOf(connection, historyId)
  if (addsNothing(head, contents, now, force)) return { recorded: false, head }

  // A trim plus one insert, rather than rewriting every version -- the reason a
  // row-per-snapshot store exists. The trim is first, since after the insert MariaDB
  // reads every row of the history to find the old ones, and not just the index. It is
  // two statements, since a DELETE that looks for them locks other histories too (#953).
  const [old] = await connection.query<RowDataPacket[]>(
    `SELECT id FROM snapshots WHERE history_id = ?
      ORDER BY taken_at DESC, id DESC OFFSET ? ROWS`,
    [historyId, MAX_SNAPSHOTS_ON_SERVER - 1],
  )
  if (old.length > 0) {
    await connection.query('DELETE FROM snapshots WHERE id IN (?)', [
      old.map(({ id }) => id as number),
    ])
  }
  const [{ insertId }] = await connection.query<ResultSetHeader>(
    'INSERT INTO snapshots (history_id, taken_at, contents) VALUES (?, ?, ?)',
    [historyId, toSql(now), contents],
  )
  if (authors.length > 0) {
    // Not those whose account is gone by now.
    await connection.query(
      'INSERT INTO snapshot_authors SELECT ?, id FROM user WHERE id IN (?)',
      [insertId, authors],
    )
  }
  return { recorded: true, head: await headOf(connection, historyId) }
}

/** Moves `from`'s history onto `to`, as `FileStore.rename` describes. */
async function moveHistory(
  connection: PoolConnection,
  projectId: string,
  from: string,
  to: string,
): Promise<void> {
  if (isHiddenName(from) || isHiddenName(to)) return

  // Locked, or it could go before the update, but after `to`'s has made way.
  // Not one with nothing in it, as a version that failed to be added leaves.
  const [rows] = await connection.query<RowDataPacket[]>(
    `SELECT id FROM histories WHERE project_id = ? AND filename = ?
        AND EXISTS (SELECT 1 FROM snapshots WHERE history_id = histories.id)
        FOR UPDATE`,
    [projectId, from],
  )
  if (rows.length === 0) return
  await connection.query('DELETE FROM histories WHERE project_id = ? AND filename = ?', [
    projectId,
    to,
  ])
  await connection.query('UPDATE histories SET filename = ? WHERE id = ?', [to, rows[0].id])
}

/** Marks a file's history deleted, as `FileStore.remove` describes. */
async function markDeleted(
  connection: PoolConnection,
  projectId: string,
  filename: string,
  now: Date,
): Promise<void> {
  const history = await findHistory(connection, projectId, filename)
  if (history === null) return

  // Only marks a history that has something in it: deleting a file that was
  // never recorded shouldn't leave a tombstone behind. Asked as its own
  // query rather than a correlated subquery inside the UPDATE, because
  // MariaDB cannot see the updated table's alias from inside a derived one.
  const [rows] = await connection.query<RowDataPacket[]>(
    'SELECT 1 FROM snapshots WHERE history_id = ? LIMIT 1',
    [history.id],
  )
  if (rows.length === 0) return

  await connection.query('UPDATE histories SET deleted_at = ? WHERE id = ?', [
    toSql(now),
    history.id,
  ])
}

export class MariaDbHistoryStore implements HistoryStore {
  constructor(private readonly sql: SqlPool) {}

  async list(projectId: string): Promise<HistoryFile[]> {
    // Joined against snapshots so a history emptied by retention does not show
    // up as a file with no versions.
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT h.filename, h.deleted_at FROM histories h
        WHERE h.project_id = ?
          AND EXISTS (SELECT 1 FROM snapshots s WHERE s.history_id = h.id)
        ORDER BY h.filename`,
      [projectId],
    )
    return rows.map((row) =>
      row.deleted_at === null
        ? { filename: row.filename as string }
        : {
            filename: row.filename as string,
            deletedAt: fromSql(row.deleted_at as Date | string),
          },
    )
  }

  async index(projectId: string, filename: string): Promise<HistoryIndex> {
    const history = await findHistory(this.sql, projectId, filename)
    if (history === null) return { snapshots: [] }

    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT id, taken_at FROM snapshots WHERE history_id = ?
        ORDER BY taken_at DESC, id DESC`,
      [history.id],
    )
    const [authors] = await this.sql.query<RowDataPacket[]>(
      `SELECT snapshot_id, user.id, user.name FROM snapshots
         JOIN snapshot_authors ON snapshot_id = snapshots.id
         JOIN user ON user.id = user_id
        WHERE history_id = ? ORDER BY user.name, user.id`,
      [history.id],
    )
    const snapshots: SnapshotRef[] = rows.map((row) => ({
      id: String(row.id),
      time: fromSql(row.taken_at as Date | string),
      authors: authors
        .filter(({ snapshot_id }) => snapshot_id === row.id)
        .map(({ id, name }): Author => ({ id: id as string, name: name as string })),
    }))

    return history.deletedAt === null
      ? { snapshots }
      : { snapshots, deletedAt: fromSql(history.deletedAt) }
  }

  async read(
    projectId: string,
    filename: string,
    id: string,
  ): Promise<string | null> {
    // Scoped by history_id as well as id, so a guessed snapshot id from another
    // project's history reads as absent rather than as their file.
    const history = await findHistory(this.sql, projectId, filename)
    if (history === null) return null

    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT contents FROM snapshots WHERE id = ? AND history_id = ?',
      [id, history.id],
    )
    return rows.length === 0 ? null : (rows[0].contents as string)
  }

  async record(
    projectId: string,
    filename: string,
    contents: string,
    now: Date,
    force: boolean,
    authors: Iterable<string> = [],
  ): Promise<RecordOutcome> {
    // No history of the IDE's own state, matching the flat-file backend.
    if (isHiddenName(filename)) return { recorded: false, head: null }

    for (let tries = 1; tries <= MAX_TRIES; tries++) {
      const historyId = await this.findOrCreate(projectId, filename)
      const outcome = await transact(this.sql, (connection) =>
        addSnapshot(connection, historyId, contents, now, force, [...authors]))
      if (outcome !== 'overtaken') return outcome
    }
    throw new Error(`The history of ${filename} went each time that it was to be added to`)
  }

  async has(projectId: string, filename: string, contents: string): Promise<boolean> {
    // By checksum, since the column would call two texts that differ in case equal.
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT 1 FROM snapshots JOIN histories ON histories.id = history_id
        WHERE project_id = ? AND filename = ? AND checksum = UNHEX(?) LIMIT 1`,
      [projectId, filename, checksum(encodeText(contents))],
    )
    return rows.length > 0
  }

  async forget(projectId: string, filename: string): Promise<boolean> {
    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        'DELETE FROM histories WHERE project_id = ? AND filename = ?', [projectId, filename]),
    )
    return result.affectedRows > 0
  }

  /** @returns the history row's id for `filename`, creating the row if absent. */
  private async findOrCreate(projectId: string, filename: string): Promise<number> {
    const existing = await findHistory(this.sql, projectId, filename)
    if (existing !== null) return existing.id

    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        `INSERT INTO histories (project_id, filename, deleted_at) VALUES (?, ?, NULL)
         ON DUPLICATE KEY UPDATE id = LAST_INSERT_ID(id)`,
        [projectId, filename],
      ),
    )
    return result.insertId
  }
}
