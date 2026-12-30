// @vitest-environment node

// Columns with the sizes and checksums of files and versions (#984, #988, #989), in a database
// that the server before made. Skipped without a MariaDB, see mariadb-stores.test.ts.

import { createHash } from 'node:crypto'
import { readFileSync } from 'node:fs'
import { createConnection, type Connection, type RowDataPacket } from 'mysql2/promise'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { applySchema } from '../../server/src/db'
import { migrate, versionOf } from '../../server/src/migrations'
import { DATABASE_URL, makeDatabase } from './database'

const here = (path: string) => readFileSync(new URL(path, import.meta.url), 'utf-8')

const SCHEMA = here('../../server/schema.sql')
const DUMP = here('scamper-before-sizes.sql')

/** Without the new tables, which come after the steps. */
const addSizes = (sql: Connection) => migrate(sql, '-- Version 3\nSELECT 1')

const open: Connection[] = []

async function connectTo(url: string): Promise<Connection> {
  const sql = await createConnection({ uri: url, multipleStatements: true, timezone: 'Z' })
  open.push(sql)
  return sql
}

const restore = () => makeDatabase('before_sizes', DUMP)

const rowsOf = async (sql: Connection, query: string) =>
  (await sql.query<RowDataPacket[]>(query))[0]

/** @returns all that was in the database before */
const everything = async (sql: Connection) => ({
  files: await rowsOf(sql, 'SELECT id, project_id, name, contents, updated_at FROM files ORDER BY id'),
  documents: await rowsOf(sql,
    'SELECT file_id, doc_id, state, stored_at FROM documents ORDER BY file_id'),
  histories: await rowsOf(sql, 'SELECT * FROM histories ORDER BY id'),
  versions: await rowsOf(sql, 'SELECT id, history_id, taken_at, contents FROM snapshots ORDER BY id'),
  authors: await rowsOf(sql, 'SELECT * FROM snapshot_authors ORDER BY snapshot_id, user_id'),
})

beforeEach(() => { vi.spyOn(console, 'log').mockReturnValue() })

afterEach(async () => {
  vi.restoreAllMocks()
  for (const sql of open.splice(0)) await sql.end().catch(() => undefined)
})

describe.skipIf(DATABASE_URL === undefined)('adding sizes', () => {
  test('tells how large everything is, and changes nothing else', async () => {
    const sql = await connectTo(await restore())
    const before = await everything(sql)
    await addSizes(sql)
    expect(await everything(sql)).toEqual(before)
    expect((await versionOf(sql))).toEqual({ version: 3, isFinished: true })

    const files = await rowsOf(sql, 'SELECT contents, preview, size FROM files')
    expect(files).toHaveLength(8)
    for (const { contents, preview, size } of files as { contents: Buffer; preview: Buffer; size: number }[]) {
      expect(preview).toEqual(contents.subarray(0, 1000))
      expect(size).toBe(contents.length)
    }
    const documents = await rowsOf(sql, 'SELECT state, size FROM documents')
    for (const { state, size } of documents) expect(size).toBe((state as Buffer).length)
    const versions = await rowsOf(sql, 'SELECT contents, checksum, size FROM snapshots')
    expect(versions.length).toBeGreaterThan(4)
    for (const { contents, checksum, size } of versions) {
      const bytes = Buffer.from(contents as string)
      expect(checksum).toEqual(createHash('sha256').update(bytes).digest())
      expect(size).toBe(bytes.length)
    }
  })

  test('leaves the tables as a new server makes them', async () => {
    const urls = await Promise.all([
      restore(),
      makeDatabase('fresh_sizes', 'CREATE TABLE user (id VARCHAR(36) PRIMARY KEY)'),
    ])
    const tables = [...SCHEMA.matchAll(/CREATE TABLE IF NOT EXISTS (\w+)/g)].map(([, name]) => name)
    const [migrated, made] = await Promise.all(urls.map(async (url) => {
      await applySchema(url)
      const sql = await connectTo(url)
      const shapes = []
      for (const table of tables) {
        const [row] = await rowsOf(sql, `SHOW CREATE TABLE ${table}`)
        shapes.push((row['Create Table'] as string).replace(/ AUTO_INCREMENT=\d+/, ''))
      }
      return shapes
    }))
    expect(migrated).toEqual(made)
  })

  test('goes on wherever it was stopped, and the older server can go on until then', async () => {
    let isStopped = true
    let stopAt = 0
    for (; isStopped; stopAt++) {
      const url = await restore()
      const sql = await connectTo(url)
      const before = await everything(sql)
      let count = 0
      const stopping = {
        query: async (statement: string, values: string[]) => {
          if (count++ === stopAt) throw new Error('stopped')
          return sql.query(statement, values)
        },
      } as unknown as Connection
      isStopped = await addSizes(stopping).then(() => false, () => true)
      // Which lets go of the lock.
      await sql.end()
      const again = await connectTo(url)
      if ((await versionOf(again)).version === 2) {
        // As a server of version 2 does.
        await again.query(
          `INSERT INTO files (project_id, name, contents, updated_at)
           SELECT id, 'since.scm', 'since', NOW(3) FROM projects LIMIT 1;
           DELETE FROM files WHERE name = 'since.scm';
           UPDATE files SET contents = CONCAT(contents, '') WHERE name = 'greek.scm'`)
      }
      await addSizes(again)
      expect(await everything(again), `stopped at ${stopAt}, and run again`).toEqual(before)
      expect(await rowsOf(again, 'SELECT id FROM files WHERE size <> LENGTH(contents)')).toEqual([])
    }
    expect(stopAt).toBeGreaterThan(6)
  }, 60_000)
})
