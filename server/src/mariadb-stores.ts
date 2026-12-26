// The durable stores, over the schema in server/schema.sql.
//
// The shape that matters is history: one row per snapshot, so listing which
// files have a history and indexing one file's versions never read a byte of
// file contents. Only `read` selects `contents`, and only for the single
// version being shown. That is the whole reason this replaced a flat file.

import { setTimeout } from 'node:timers/promises'

import type { QueryError, RowDataPacket, ResultSetHeader } from 'mysql2'
import type { Pool as SqlPool, PoolConnection } from 'mysql2/promise'

import { isHiddenName, type FileEntry } from '../../src/fs/fs'
import type { Access, Member, Sharing } from '../../src/live/sharing'
import { addsNothing, MAX_SNAPSHOTS } from '../../src/history/policy'
import type {
  HistoryFile,
  HistoryIndex,
  Snapshot,
  SnapshotRef,
} from '../../src/history/history'
import type { FileName } from './documents'
import {
  checksum,
  encodeText,
  mayReplace,
  previewOf,
  type DocumentStore,
  type FileStore,
  type FoundFile,
  type HistoryStore,
  type RecordOutcome,
  type ShareStore,
  type StoredDocument,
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

/** What another transaction can do to ours: a deadlock, or a row that it changed. */
const OVERTAKEN = [1213, 1020]

/** How often to try again what others keep getting in the way of. */
const MAX_TRIES = 4

/** @returns true iff `error` is the database's, with one of `numbers` */
function isSqlError(error: unknown, ...numbers: number[]): boolean {
  return error instanceof Error
    && numbers.includes((error as Partial<QueryError>).errno ?? 0)
}

/** Does `work`, and again from the start if another transaction got in its way. */
async function retrying<T>(work: () => Promise<T>): Promise<T> {
  for (let tries = 1; ; tries++) {
    try {
      return await work()
    } catch (error) {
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

export class MariaDbFileStore implements FileStore {
  constructor(private readonly sql: SqlPool) {}

  async list(userId: string): Promise<FileEntry[]> {
    // Only the opening bytes, not the whole file. A listing runs on every file
    // switch, and previews are five lines: pulling megabytes of image out of
    // the database to throw away was already wasteful for text and became
    // untenable once files could be binary (#385).
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT name, LEFT(contents, ${PREVIEW_BYTES.toString()}) AS contents
         FROM files WHERE user_id = ? ORDER BY name`,
      [userId],
    )
    return rows.map((row) => ({
      name: row.name as string,
      preview: previewOf(row.name as string, toBytes(row.contents)),
      isDirectory: false,
    }))
  }

  async read(userId: string, name: string): Promise<Uint8Array | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT contents FROM files WHERE user_id = ? AND name = ?',
      [userId, name],
    )
    return rows.length === 0 ? undefined : toBytes(rows[0].contents)
  }

  async write(
    userId: string,
    name: string,
    contents: Uint8Array,
    expected?: string,
  ): Promise<boolean> {
    if (expected === undefined) {
      // The unique key on (user_id, name) makes this "create or replace".
      await this.sql.query(
        `INSERT INTO files (user_id, name, contents, updated_at) VALUES (?, ?, ?, ?)
         ON DUPLICATE KEY UPDATE contents = VALUES(contents), updated_at = VALUES(updated_at)`,
        [userId, name, toBuffer(contents), toSql(new Date())],
      )
      return true
    }

    // Only a row that exists is ever locked. Locking one that does not locks the
    // gap where it would go, which several saves can do at once, and then none of
    // them can create its file (#901).
    for (let tries = 1; tries <= MAX_TRIES; tries++) {
      const saved = (await this.exists(userId, name))
        ? await this.replace(userId, name, contents, expected)
        : await this.create(userId, name, contents)
      if (saved !== 'overtaken') return saved
    }
    throw new Error(`${name} came or went each time that it was to be saved`)
  }

  private async exists(userId: string, name: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM files WHERE user_id = ? AND name = ?',
      [userId, name],
    )
    return rows.length > 0
  }

  /** @returns true, or 'overtaken' if there is a file `name` by now */
  private async create(
    userId: string,
    name: string,
    contents: Uint8Array,
  ): Promise<true | 'overtaken'> {
    try {
      await retrying(() =>
        this.sql.query(
          'INSERT INTO files (user_id, name, contents, updated_at) VALUES (?, ?, ?, ?)',
          [userId, name, toBuffer(contents), toSql(new Date())],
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
    userId: string,
    name: string,
    contents: Uint8Array,
    expected: string,
  ): Promise<boolean | 'overtaken'> {
    return transact<boolean | 'overtaken'>(this.sql, async (connection) => {
      // FOR UPDATE keeps the row as it is until the write below, so that of
      // two saves that expect the same text, the second sees the first's.
      const [rows] = await connection.query<RowDataPacket[]>(
        'SELECT id, contents FROM files WHERE user_id = ? AND name = ? FOR UPDATE',
        [userId, name],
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

  async remove(userId: string, name: string, now: Date): Promise<boolean> {
    return transact(this.sql, async (connection) => {
      const [result] = await connection.query<ResultSetHeader>(
        'DELETE FROM files WHERE user_id = ? AND name = ?',
        [userId, name],
      )
      if (result.affectedRows === 0) return false
      await markDeleted(connection, userId, name, now)
      return true
    })
  }

  async rename(userId: string, from: string, to: string): Promise<boolean> {
    // Delete-then-rename in one transaction: overwriting `to` and moving
    // `from` onto it must not be separately observable, or an interruption
    // leaves the user with two copies or none.
    return transact(this.sql, async (connection) => {
      await connection.query('DELETE FROM files WHERE user_id = ? AND name = ?', [
        userId,
        to,
      ])
      const [result] = await connection.query<ResultSetHeader>(
        'UPDATE files SET name = ? WHERE user_id = ? AND name = ?',
        [to, userId, from],
      )
      // If there was no `from` to move, the delete above must not stand --
      // otherwise renaming a file that is already gone destroys whatever
      // happened to be sitting at the destination.
      if (result.affectedRows === 0) return false
      await moveHistory(connection, userId, from, to)
      return true
    })
  }
}

export class MariaDbDocumentStore implements DocumentStore {
  constructor(private readonly sql: SqlPool) {}

  async idOf(userId: string, name: string): Promise<string | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT doc_id FROM documents JOIN files ON files.id = file_id
        WHERE user_id = ? AND name = ?`,
      [userId, name],
    )
    return rows.length === 0 ? undefined : (rows[0].doc_id as string)
  }

  async ownerOf(id: string): Promise<string | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT user_id FROM documents JOIN files ON files.id = file_id
        WHERE doc_id = ?`,
      [id],
    )
    return rows.length === 0 ? undefined : (rows[0].user_id as string)
  }

  async read(id: string): Promise<StoredDocument | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT user_id, name, contents, state FROM documents
         JOIN files ON files.id = file_id WHERE doc_id = ?`,
      [id],
    )
    return rows.length === 0
      ? undefined
      : {
          owner: rows[0].user_id as string,
          name: rows[0].name as string,
          contents: toBytes(rows[0].contents),
          state: toBytes(rows[0].state),
        }
  }

  async create(
    userId: string,
    name: string,
    id: string,
    state: Uint8Array,
  ): Promise<string | undefined> {
    try {
      await retrying(() =>
        this.sql.execute(
          `INSERT INTO documents (file_id, doc_id, state, stored_at)
           SELECT id, ?, ?, ? FROM files WHERE user_id = ? AND name = ?`,
          [id, toBuffer(state), toSql(new Date()), userId, name],
        ),
      )
    } catch (error) {
      if (!isSqlError(error, DUPLICATE_KEY)) throw error
    }
    return this.idOf(userId, name)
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

/** The files that others have shared, as {@link FoundFile}s. */
const FOUND_FILES = `
  SELECT files.id, files.name, files.user_id AS owner, user.name AS ownerName, access
    FROM file_members
    JOIN files ON files.id = file_id
    JOIN user ON user.id = files.user_id`

export class MariaDbShareStore implements ShareStore {
  constructor(private readonly sql: SqlPool) {}

  async sharingOf({ owner, name }: FileName): Promise<Sharing | undefined> {
    const [files] = await this.sql.query<RowDataPacket[]>(
      'SELECT id FROM files WHERE user_id = ? AND name = ?',
      [owner, name],
    )
    if (files.length === 0) return undefined

    const { id } = files[0]
    const [links] = await this.sql.query<RowDataPacket[]>(
      'SELECT access, token FROM file_links WHERE file_id = ?',
      [id],
    )
    const [members] = await this.sql.query<RowDataPacket[]>(
      `SELECT user.id, user.name, access FROM file_members
         JOIN user ON user.id = user_id
        WHERE file_id = ? ORDER BY joined_at, user.id`,
      [id],
    )
    return {
      links: Object.fromEntries(
        links.map(({ access, token }) => [access as Access, token as string])),
      members: members.map((member) => ({ ...member }) as Member),
    }
  }

  async addLink({ owner, name }: FileName, access: Access, token: string): Promise<void> {
    await retrying(() =>
      this.sql.query(
        `INSERT INTO file_links (file_id, access, token)
         SELECT id, ?, ? FROM files WHERE user_id = ? AND name = ?
         ON DUPLICATE KEY UPDATE file_links.token = file_links.token`,
        [access, token, owner, name],
      ),
    )
  }

  async removeLink({ owner, name }: FileName, access: Access): Promise<void> {
    await retrying(() =>
      this.sql.query(
        `DELETE file_links FROM file_links JOIN files ON files.id = file_id
          WHERE files.user_id = ? AND name = ? AND access = ?`,
        [owner, name, access],
      ),
    )
  }

  async remove({ owner, name }: FileName, userId?: string): Promise<void> {
    await transact(this.sql, async (connection) => {
      // The links first, as `join` reads them before it adds a member. The other way
      // round, each could wait for the other.
      await connection.query(
        `DELETE file_links FROM file_links JOIN files ON files.id = file_id
          WHERE files.user_id = ? AND name = ?`,
        [owner, name],
      )
      await connection.query(
        `DELETE file_members FROM file_members JOIN files ON files.id = file_id
          WHERE files.user_id = ? AND name = ? AND (? IS NULL OR file_members.user_id = ?)`,
        [owner, name, userId ?? null, userId ?? null],
      )
    })
  }

  async linked(token: string): Promise<(FileName & { id: string }) | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT id, user_id, name FROM file_links JOIN files ON files.id = file_id
        WHERE token = ?`,
      [token],
    )
    return rows.length === 0
      ? undefined
      : {
          id: String(rows[0].id),
          owner: rows[0].user_id as string,
          name: rows[0].name as string,
        }
  }

  async join(userId: string, token: string): Promise<void> {
    await retrying(() =>
      this.sql.query(
        `INSERT INTO file_members (file_id, user_id, access, joined_at)
         SELECT file_id, ?, access, ? FROM file_links WHERE token = ?
         ON DUPLICATE KEY UPDATE file_members.access =
           IF(file_members.access = 'edit', 'edit', VALUES(access))`,
        [userId, toSql(new Date()), token],
      ),
    )
  }

  async leave(userId: string, id: string): Promise<void> {
    await retrying(() =>
      this.sql.query('DELETE FROM file_members WHERE user_id = ? AND file_id = ?', [
        userId,
        id,
      ]),
    )
  }

  async sharedWith(userId: string): Promise<FoundFile[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `${FOUND_FILES} WHERE file_members.user_id = ? ORDER BY files.name, files.id`,
      [userId],
    )
    return rows.map(toFoundFile)
  }

  async find(userId: string, id: string): Promise<FoundFile | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `${FOUND_FILES} WHERE file_members.user_id = ? AND files.id = ?`,
      [userId, id],
    )
    // The database takes `1a` for 1.
    return rows.map(toFoundFile).find((file) => file.id === id)
  }

  async accessTo(userId: string, docId: string): Promise<Access | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT IF(files.user_id = ?, 'edit', access) AS access
         FROM documents
         JOIN files ON files.id = documents.file_id
         LEFT JOIN file_members
           ON file_members.file_id = files.id AND file_members.user_id = ?
        WHERE doc_id = ?`,
      [userId, userId, docId],
    )
    return (rows.at(0)?.access as Access | null | undefined) ?? undefined
  }
}

function toFoundFile(row: RowDataPacket): FoundFile {
  return { ...row, id: String(row.id) } as FoundFile
}

// ---------- history, also as a part of what is done to a file ----------

/** What a query can be sent to: the pool, or the connection of a transaction. */
type Sql = SqlPool | PoolConnection

/** @returns the history row for `filename`, or null if there is none yet. */
async function findHistory(
  sql: Sql,
  userId: string,
  filename: string,
): Promise<{ id: number; deletedAt: Date | string | null } | null> {
  const [rows] = await sql.query<RowDataPacket[]>(
    'SELECT id, deleted_at FROM histories WHERE user_id = ? AND filename = ?',
    [userId, filename],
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

  await connection.query(
    'INSERT INTO snapshots (history_id, taken_at, contents) VALUES (?, ?, ?)',
    [historyId, toSql(now), contents],
  )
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
  userId: string,
  from: string,
  to: string,
): Promise<void> {
  if (isHiddenName(from) || isHiddenName(to)) return

  // Locked, or it could go before the update, but after `to`'s has made way.
  // Not one with nothing in it, as a version that failed to be added leaves.
  const [rows] = await connection.query<RowDataPacket[]>(
    `SELECT id FROM histories WHERE user_id = ? AND filename = ?
        AND EXISTS (SELECT 1 FROM snapshots WHERE history_id = histories.id)
        FOR UPDATE`,
    [userId, from],
  )
  if (rows.length === 0) return
  await connection.query('DELETE FROM histories WHERE user_id = ? AND filename = ?', [
    userId,
    to,
  ])
  await connection.query('UPDATE histories SET filename = ? WHERE id = ?', [to, rows[0].id])
}

/** Marks a file's history deleted, as `FileStore.remove` describes. */
async function markDeleted(
  connection: PoolConnection,
  userId: string,
  filename: string,
  now: Date,
): Promise<void> {
  const history = await findHistory(connection, userId, filename)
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

  async list(userId: string): Promise<HistoryFile[]> {
    // Joined against snapshots so a history emptied by retention does not show
    // up as a file with no versions.
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT h.filename, h.deleted_at FROM histories h
        WHERE h.user_id = ?
          AND EXISTS (SELECT 1 FROM snapshots s WHERE s.history_id = h.id)
        ORDER BY h.filename`,
      [userId],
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

  async index(userId: string, filename: string): Promise<HistoryIndex> {
    const history = await findHistory(this.sql, userId, filename)
    if (history === null) return { snapshots: [] }

    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT id, taken_at FROM snapshots WHERE history_id = ?
        ORDER BY taken_at DESC, id DESC`,
      [history.id],
    )
    const snapshots: SnapshotRef[] = rows.map((row) => ({
      id: String(row.id),
      time: fromSql(row.taken_at as Date | string),
    }))

    return history.deletedAt === null
      ? { snapshots }
      : { snapshots, deletedAt: fromSql(history.deletedAt) }
  }

  async read(
    userId: string,
    filename: string,
    id: string,
  ): Promise<string | null> {
    // Scoped by history_id as well as id, so a guessed snapshot id from another
    // user's history reads as absent rather than as their file.
    const history = await findHistory(this.sql, userId, filename)
    if (history === null) return null

    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT contents FROM snapshots WHERE id = ? AND history_id = ?',
      [id, history.id],
    )
    return rows.length === 0 ? null : (rows[0].contents as string)
  }

  async record(
    userId: string,
    filename: string,
    contents: string,
    now: Date,
    force: boolean,
  ): Promise<RecordOutcome> {
    // No history of the IDE's own state, matching the flat-file backend.
    if (isHiddenName(filename)) return { recorded: false, head: null }

    for (let tries = 1; tries <= MAX_TRIES; tries++) {
      const historyId = await this.findOrCreate(userId, filename)
      const outcome = await transact(this.sql, (connection) =>
        addSnapshot(connection, historyId, contents, now, force))
      if (outcome !== 'overtaken') return outcome
    }
    throw new Error(`The history of ${filename} went each time that it was to be added to`)
  }

  async has(userId: string, filename: string, contents: string): Promise<boolean> {
    // By checksum, since the column would call two texts that differ in case equal.
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT 1 FROM snapshots JOIN histories ON histories.id = history_id
        WHERE user_id = ? AND filename = ? AND SHA2(contents, 256) = ? LIMIT 1`,
      [userId, filename, checksum(encodeText(contents))],
    )
    return rows.length > 0
  }

  /** @returns the history row's id for `filename`, creating the row if absent. */
  private async findOrCreate(userId: string, filename: string): Promise<number> {
    const existing = await findHistory(this.sql, userId, filename)
    if (existing !== null) return existing.id

    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        `INSERT INTO histories (user_id, filename, deleted_at) VALUES (?, ?, NULL)
         ON DUPLICATE KEY UPDATE id = LAST_INSERT_ID(id)`,
        [userId, filename],
      ),
    )
    return result.insertId
  }
}
