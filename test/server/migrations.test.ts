// @vitest-environment node

// The version of a database, and the steps from one to the next. What the steps do is in
// migrate-projects.test.ts. Most need a MariaDB, see mariadb-stores.test.ts.

import { readFileSync } from 'node:fs'
import { createConnection, type Connection, type RowDataPacket } from 'mysql2/promise'
import { afterEach, describe, expect, test } from 'vitest'

import { applySchema } from '../../server/src/db'
import { migrate, versionIn, versionOf, type Step } from '../../server/src/migrations'
import { DATABASE_URL, makeDatabase } from './database'

const SCHEMA = readFileSync(new URL('../../server/schema.sql', import.meta.url), 'utf-8')
const NEWEST = versionIn(SCHEMA)
/** BetterAuth's, which ours refer to. */
const USERS = 'CREATE TABLE user (id VARCHAR(36) PRIMARY KEY)'

test('the version is a line of schema.sql, or 1 in those from before', () => {
  expect(NEWEST).toBeGreaterThanOrEqual(2)
  expect(versionIn('-- Version 12\nCREATE TABLE a (b INT);')).toBe(12)
  expect(versionIn('-- In Version 3 of MariaDB\nCREATE TABLE a (b INT);')).toBe(1)
})

describe.skipIf(DATABASE_URL === undefined)('a database', () => {
  let sql: Connection
  let done: string[] = []

  async function connectTo(url: string): Promise<Connection> {
    sql = await createConnection({ uri: url, multipleStatements: true })
    return sql
  }

  /** @returns a step that says what it does, and fails in `fails` until that is taken out */
  const step = (name: string, fails = new Set<string>()): Step => {
    const run = (part: string) => () => {
      done.push(`${part} ${name}`)
      return fails.has(part) ? Promise.reject(new Error(`${part} failed`)) : Promise.resolve()
    }
    return { prepare: run('prepare'), change: run('change') }
  }

  /** @returns a schema.sql of `version`, whose table has a column that is `added` */
  const schema = (version: number, added = '') =>
    `-- Version ${version}\nCREATE TABLE IF NOT EXISTS files (id INT ${added})`

  const versions = async () => (await sql.query(
    `SELECT version, finished_at IS NOT NULL AS isFinished FROM schema_versions
      ORDER BY version`))[0]

  const version = async () => (await versionOf(sql)).version

  const columns = async () => (await sql.query<RowDataPacket[]>('SHOW COLUMNS FROM files'))[0]
    .map(({ Field }) => Field as string)

  afterEach(async () => {
    done = []
    await sql.end()
  })

  test('that is new has the newest version, without any step', async () => {
    await connectTo(await makeDatabase('versions', USERS))
    expect(await version()).toBe(0)
    await migrate(sql, schema(3), { 2: step('2'), 3: step('3') })
    expect(done).toEqual([])
    expect(await versions()).toEqual([{ version: 3, isFinished: 1 }])
  })

  test('that is new still is if its tables could not all be made', async () => {
    await connectTo(await makeDatabase('versions', USERS))
    const steps = { 2: step('2') }
    await expect(migrate(sql, `${schema(2)}; SELECT nothing`, steps)).rejects.toThrow('nothing')
    expect(await columns()).toEqual(['id'])
    await migrate(sql, schema(2), steps)
    expect(done).toEqual([])
    expect(await versions()).toEqual([{ version: 2, isFinished: 1 }])
  })

  test('goes from one version to the next, and through each step once', async () => {
    await connectTo(await makeDatabase('versions', schema(1)))
    expect(await version()).toBe(1)
    const steps = { 2: step('2'), 3: step('3'), 4: step('4') }
    await migrate(sql, schema(3), steps)
    expect(done).toEqual(['prepare 2', 'change 2', 'prepare 3', 'change 3'])
    expect(await version()).toBe(3)

    await migrate(sql, schema(3), steps)
    expect(done).toHaveLength(4)
    await migrate(sql, schema(4), steps)
    expect(done.slice(4)).toEqual(['prepare 4', 'change 4'])
  })

  test('is as the version before left it when a step begins', async () => {
    await connectTo(await makeDatabase('versions', schema(1)))
    const seen: string[][] = []
    const add = (column: string): Step => ({
      prepare: async () => { seen.push(await columns()) },
      change: async () => { await sql.query(`ALTER TABLE files ADD COLUMN ${column} INT`) },
    })
    const newTable = '; CREATE TABLE IF NOT EXISTS other (c INT)'
    await migrate(sql, schema(3, ', a INT, b INT') + newTable, { 2: add('a'), 3: add('b') })
    expect(seen).toEqual([['id'], ['id', 'a']])
    expect(await columns()).toEqual(['id', 'a', 'b'])
    await sql.query('SELECT c FROM other')
  })

  test('is of the version before until a step begins to change it', async () => {
    await connectTo(await makeDatabase('versions', schema(1)))
    const fails = new Set(['prepare'])
    const steps = { 2: step('2', fails), 3: step('3') }
    await expect(migrate(sql, schema(3), steps)).rejects.toThrow('prepare failed')
    expect(await version()).toBe(1)

    fails.clear()
    fails.add('change')
    await expect(migrate(sql, schema(3), steps)).rejects.toThrow('change failed')
    expect(await versions()).toEqual([{ version: 2, isFinished: 0 }])

    // Half way, so all of the step is done again.
    fails.clear()
    done = []
    await migrate(sql, schema(3), steps)
    expect(done).toEqual(['prepare 2', 'change 2', 'prepare 3', 'change 3'])
    expect(await versions())
      .toEqual([{ version: 2, isFinished: 1 }, { version: 3, isFinished: 1 }])
  })

  test('says if there is no step to a version', async () => {
    await connectTo(await makeDatabase('versions', schema(1)))
    await expect(migrate(sql, schema(3), { 2: step('2') })).rejects.toThrow('no step to version 3')
    expect(await version()).toBe(2)
  })

  test('that is newer than the server is left alone', async () => {
    const url = await makeDatabase('versions', USERS)
    await applySchema(url)
    await connectTo(url)
    expect(await version()).toBe(NEWEST)
    await sql.query(
      `INSERT INTO schema_versions VALUES (${NEWEST + 1}, NOW(), NOW());
       RENAME TABLE snapshots TO elsewhere`)
    await expect(applySchema(url)).rejects.toThrow(`only knows version ${NEWEST}`)
    expect((await sql.query('SHOW TABLES LIKE \'snapshots\''))[0]).toEqual([])
  })
})
