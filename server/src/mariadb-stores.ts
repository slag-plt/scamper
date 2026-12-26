// The durable stores, over the schema in server/schema.sql.
//
// The shape that matters is history: one row per snapshot, so listing which
// files have a history and indexing one file's versions never read a byte of
// file contents. Only `read` selects `contents`, and only for the single
// version being shown. That is the whole reason this replaced a flat file.

import { randomUUID } from 'node:crypto'
import { setTimeout } from 'node:timers/promises'

import type { QueryError, RowDataPacket, ResultSetHeader } from 'mysql2'
import type { Pool as SqlPool, PoolConnection } from 'mysql2/promise'

import { isHiddenName, type FileEntry } from '../../src/fs/fs'
import type { Access, Member, ProjectEntry, Role, Sharing } from '../../src/fs/projects'
import { addsNothing, MAX_SNAPSHOTS } from '../../src/history/policy'
import type {
  Author,
  HistoryFile,
  HistoryIndex,
  Snapshot,
  SnapshotRef,
} from '../../src/history/history'
import { Documents } from './documents'
import { Shares } from './shares'
import {
  checksum,
  encodeText,
  mayReplace,
  previewOf,
  ProjectGone,
  type DocumentStore,
  type FileStore,
  type HistoryStore,
  type NewProject,
  type Projects,
  type RecordOutcome,
  type Refused,
  type SharingStore,
  type StoredDocument,
  type Stores,
  type Transfer,
  type Transfers,
} from './stores'

/**
 * MariaDB stores DATETIME without a zone. Every time written is UTC and every
 * time read is stamped back as UTC, so a server whose clock is local does not
 * silently shift a student's history.
 */
function toSql(time: Date): string {
  return time.toISOString().slice(0, 23).replace('T', ' ')
}

/** @returns an ISO-8601 UTC timestamp for a DATETIME(3) read back. */
function fromSql(value: Date | string): string {
  return typeof value === 'string'
    ? `${value.replace(' ', 'T')}Z`
    : value.toISOString()
}

/**
 * How many leading bytes of a file a listing reads to build its preview.
 *
 * Generous next to the five lines `previewOf` keeps, so a file with long lines
 * still has something to show, and small enough that a listing of fifty files
 * is kilobytes rather than megabytes.
 */
const PREVIEW_BYTES = 1000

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

const DUPLICATE_KEY = 1062

/** For a row that refers to one that is not there. */
const NO_PARENT = 1452

/** What another transaction can do to ours: a deadlock, or a row that it changed. */
const OVERTAKEN = [1213, 1020]

/** How often to try again what others keep getting in the way of. */
const MAX_TRIES = 4

/** @returns true iff `error` is the database's, with one of `numbers` */
function isSqlError(error: unknown, ...numbers: number[]): boolean {
  return error instanceof Error
    && numbers.includes((error as Partial<QueryError>).errno ?? 0)
}

/**
 * Does `work`, and again from the start if another transaction got in its way.
 * @throws ProjectGone if what it adds is in a project that is deleted by now
 */
async function retrying<T>(work: () => Promise<T>): Promise<T> {
  for (let tries = 1; ; tries++) {
    try {
      return await work()
    } catch (error) {
      if (isSqlError(error, NO_PARENT)) throw new ProjectGone()
      if (tries === MAX_TRIES || !isSqlError(error, ...OVERTAKEN)) throw error
      // Each after a different while, or those that met would meet again.
      await setTimeout(Math.random() * 20 * tries)
    }
  }
}

/**
 * Runs `work` in a transaction, which stands unless it answers false or
 * 'overtaken'. It may run more than once: see {@link retrying}.
 * @returns what `work` answered
 */
function transact<T>(
  sql: SqlPool,
  work: (connection: PoolConnection) => Promise<T>,
): Promise<T> {
  return retrying(() => transactOnce(sql, work))
}

async function transactOnce<T>(
  sql: SqlPool,
  work: (connection: PoolConnection) => Promise<T>,
): Promise<T> {
  const connection = await sql.getConnection()
  try {
    await connection.beginTransaction()
    const answer = await work(connection)
    const stands = answer !== false && answer !== 'overtaken'
    await (stands ? connection.commit() : connection.rollback())
    return answer
  } catch (error) {
    await connection.rollback()
    throw error
  } finally {
    connection.release()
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

/** @returns the storage of a server whose files are in the database behind `sql` */
export function mariaDbStores(sql: SqlPool, isLive: boolean): Stores {
  const projects = new MariaDbProjects(sql)
  const files = new MariaDbFileStore(sql)
  const history = new MariaDbHistoryStore(sql)
  const documents = new Documents(
    { projects, files, history, documents: new MariaDbDocumentStore(sql) }, isLive)
  return {
    projects,
    shares: new Shares(new MariaDbSharingStore(sql), projects, documents),
    files,
    history,
    documents,
    reachable: () => ping(sql),
  }
}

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
      `SELECT role ${PROJECTS_OF} WHERE id = ?`,
      [userId, userId, userId, projectId],
    )
    return rows[0]?.role as Role | undefined
  }

  async list(userId: string): Promise<ProjectEntry[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT mine.id, mine.name, user.name AS owner, role,
              scratch_of IS NOT NULL AS isScratch,
              archived_projects.project_id IS NOT NULL AS isArchived,
              GREATEST(created_at, COALESCE(
                (SELECT MAX(updated_at) FROM files WHERE project_id = mine.id),
                created_at)) AS changedAt
         ${PROJECTS_OF} JOIN user ON user.id = owner_id
         LEFT JOIN archived_projects ON project_id = mine.id AND user_id = ?
        ORDER BY changedAt DESC, mine.id`,
      [userId, userId, userId, userId],
    )
    if (rows.length === 0) return []

    const [members] = await this.sql.query<RowDataPacket[]>(
      `SELECT project_id, user.name FROM project_members JOIN user ON user.id = user_id
        WHERE project_id IN (?) AND user_id <> ? ORDER BY joined_at, user.id`,
      [rows.map(({ id }) => id as string), userId],
    )
    return rows.map((row) => ({
      id: row.id as string,
      name: row.name as string,
      owner: row.owner as string,
      role: row.role as Role,
      others: [
        ...(row.role === 'owner' ? [] : [row.owner as string]),
        ...members.filter((each) => each.project_id === row.id).map((each) => each.name as string),
      ],
      isScratch: row.isScratch === 1,
      isArchived: row.isArchived === 1,
      changedAt: fromSql(row.changedAt as Date | string),
    }))
  }

  create({ id, ownerId, name }: NewProject, files?: Transfers) {
    return unlessRefused(this.sql, async (connection) => {
      await connection.query(
        'INSERT INTO projects (id, owner_id, name, created_at) VALUES (?, ?, ?, ?)',
        [id, ownerId, name, toSql(new Date())],
      )
      return files && transfer(connection, id, files)
    })
  }

  addFiles(projectId: string, files: Transfers) {
    return unlessRefused(this.sql, (connection) => transfer(connection, projectId, files))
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
      'SELECT 1 FROM projects WHERE id = ? AND scratch_of IS NULL',
      [projectId],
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

/**
 * Leaves `userId` without any project. Each that others may edit goes to whoever of them
 * joined first, and the rest are deleted.
 */
export async function giveUpProjects(sql: SqlPool, userId: string): Promise<void> {
  await transact(sql, async (connection) => {
    await connection.query(
      `UPDATE projects JOIN project_members AS heir ON heir.project_id = id
          SET owner_id = heir.user_id
        WHERE owner_id = ? AND access = 'edit' AND NOT EXISTS (
          SELECT 1 FROM project_members AS earlier
           WHERE earlier.project_id = id AND earlier.access = 'edit'
             AND (earlier.joined_at, earlier.user_id) < (heir.joined_at, heir.user_id))`,
      [userId],
    )
    // Nobody is both an owner and a member.
    await connection.query(
      `DELETE project_members FROM project_members JOIN projects ON id = project_id
        WHERE user_id = owner_id`,
    )
    await connection.query('DELETE FROM projects WHERE owner_id = ?', [userId])
  })
}

/**
 * The projects that someone has a part in, as `mine`, each with their `role`. This alone
 * says who has one. Takes their id three times.
 */
const PROJECTS_OF = `FROM (
  SELECT projects.*, IF(owner_id = ?, 'owner', access) AS role FROM projects
    LEFT JOIN project_members ON project_id = projects.id AND user_id = ?
   WHERE owner_id = ? OR access IS NOT NULL) AS mine`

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

  async addLink(projectId: string, access: Access, token: string): Promise<boolean> {
    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        `INSERT INTO project_links (project_id, access, token)
         SELECT id, ?, ? FROM projects WHERE id = ? AND scratch_of IS NULL
         ON DUPLICATE KEY UPDATE project_links.token = project_links.token`,
        [access, token, projectId],
      ),
    )
    return result.affectedRows > 0
  }

  async removeLink(projectId: string, access: Access): Promise<void> {
    await retrying(() =>
      this.sql.query('DELETE FROM project_links WHERE project_id = ? AND access = ?', [
        projectId,
        access,
      ]),
    )
  }

  async remove(projectId: string, userId?: string): Promise<void> {
    await transact(this.sql, async (connection) => {
      // The links first, as `join` reads them before it adds a member. The other way
      // round, each could wait for the other.
      await connection.query('DELETE FROM project_links WHERE project_id = ?', [projectId])
      await connection.query(
        'DELETE FROM project_members WHERE project_id = ? AND (? IS NULL OR user_id = ?)',
        [projectId, userId ?? null, userId ?? null],
      )
    })
  }

  async linked(token: string): Promise<string | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT project_id FROM project_links WHERE token = ?',
      [token],
    )
    return rows[0]?.project_id as string | undefined
  }

  async join(userId: string, token: string): Promise<void> {
    await transact(this.sql, async (connection) => {
      await connection.query(
        `INSERT INTO project_members (project_id, user_id, access, joined_at)
         SELECT id, ?, access, ? FROM project_links JOIN projects ON id = project_id
          WHERE token = ? AND owner_id <> ?
         ON DUPLICATE KEY UPDATE project_members.access =
           IF(project_members.access = 'edit', 'edit', VALUES(access))`,
        [userId, toSql(new Date()), token, userId],
      )
      await connection.query(
        `DELETE archived_projects FROM archived_projects JOIN project_links USING (project_id)
          WHERE token = ? AND user_id = ?`,
        [token, userId],
      )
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
    // Only the opening bytes, not the whole file. A listing runs on every file
    // switch, and previews are five lines: pulling megabytes of image out of
    // the database to throw away was already wasteful for text and became
    // untenable once files could be binary (#385).
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT name, LEFT(contents, ${PREVIEW_BYTES.toString()}) AS contents
         FROM files WHERE project_id = ? ORDER BY name`,
      [projectId],
    )
    return rows.map((row) => ({
      name: row.name as string,
      preview: previewOf(row.name as string, toBytes(row.contents)),
      isDirectory: false,
    }))
  }

  async read(projectId: string, name: string): Promise<Uint8Array | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT contents FROM files WHERE project_id = ? AND name = ?',
      [projectId, name],
    )
    return rows.length === 0 ? undefined : toBytes(rows[0].contents)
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
): Promise<Refused | undefined> {
  for (const file of files) {
    const refused = await transferOne(connection, from, to, file)
    if (refused !== undefined) return refused
  }
  return undefined
}

async function transferOne(
  connection: PoolConnection,
  from: string,
  to: string,
  file: Transfer,
): Promise<Refused | undefined> {
  try {
    const wasThere = await (file.isMoved ? moveOne : copyOne)(connection, from, to, file)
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
    [to, as, rows[0].contents, toSql(new Date())],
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
  ): Promise<boolean> {
    const now = toSql(new Date())
    // One statement, so that it happens as a whole. And not an insert, so that it
    // cannot bring back a file that was deleted. Prepared, or the bytes would be
    // sent as twice as much text.
    const [result] = await retrying(() =>
      this.sql.execute<ResultSetHeader>(
        `UPDATE files JOIN documents ON file_id = files.id
            SET contents = ?, updated_at = ?, state = ?, stored_at = ?
          WHERE doc_id = ? AND SHA2(contents, 256) = ?`,
        [toBuffer(contents), now, toBuffer(state), now, id, expected],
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
  // One insert plus a trim, rather than rewriting every version -- the reason
  // a row-per-snapshot store exists. MAX_SNAPSHOTS comes from the module the
  // client applies too, so the two cannot drift.
  await connection.query(
    `DELETE FROM snapshots WHERE history_id = ? AND id NOT IN (
       SELECT id FROM (
         SELECT id FROM snapshots WHERE history_id = ?
          ORDER BY taken_at DESC, id DESC LIMIT ?
       ) AS keep
     )`,
    [historyId, historyId, MAX_SNAPSHOTS],
  )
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
        WHERE project_id = ? AND filename = ? AND SHA2(contents, 256) = ? LIMIT 1`,
      [projectId, filename, checksum(encodeText(contents))],
    )
    return rows.length > 0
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
