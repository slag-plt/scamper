// @vitest-environment node

// Moving files from accounts into projects (#903), on databases that older servers
// made. Skipped without a MariaDB, see mariadb-stores.test.ts. The last two need Docker
// too, for a MariaDB of their own.

import { execFileSync } from 'node:child_process'
import { readFileSync } from 'node:fs'
import { createConnection, type Connection, type RowDataPacket } from 'mysql2/promise'
import { afterEach, describe, expect, test, vi } from 'vitest'

import { applySchema } from '../../server/src/db'
import { migrate, versionOf } from '../../server/src/migrations'
import { DATABASE_URL, makeDatabase } from './database'
import { freePort } from './server-process'

const here = (path: string) => readFileSync(new URL(path, import.meta.url), 'utf-8')

const SCHEMA = here('../../server/schema.sql')
const DUMPS = ['scamper-4.11.0.sql', 'scamper-before-projects.sql'] as const

/** Without the new tables, which come after the steps. */
const moveToProjects = (sql: Connection) => migrate(sql, '-- Version 2\nSELECT 1')

const open: Connection[] = []

async function connectTo(url: string): Promise<Connection> {
  const sql = await createConnection({ uri: url, multipleStatements: true, timezone: 'Z' })
  open.push(sql)
  return sql
}

/** @returns the URL of a new database with what is in `dump` */
const restore = (dump: string): Promise<string> =>
  makeDatabase(dump.replace(/\W/g, '_'), here(dump))

/** @returns `sql`, calling `before` with each statement that it is about to run */
function watched(sql: Connection, before: (statement: string) => unknown): Connection {
  const query = async (statement: string, values: string[]) => {
    await before(statement)
    return sql.query(statement, values)
  }
  return { query } as unknown as Connection
}

const rowsOf = async (sql: Connection, query: string) =>
  (await sql.query<RowDataPacket[]>(query))[0]

const isByAccount = async (sql: Connection, table: string) =>
  (await rowsOf(sql, `SHOW COLUMNS FROM ${table} LIKE 'user_id'`)).length > 0

/** @returns every file, history, version and document, and whose it is */
async function everything(sql: Connection) {
  const owner = async (table: string) =>
    await isByAccount(sql, table)
      ? 'user_id'
      // Nobody, unless it is in their Scratch project.
      : '(SELECT scratch_of FROM projects WHERE id = project_id AND owner_id = scratch_of)'
  return {
    files: await rowsOf(sql,
      `SELECT id, ${await owner('files')} AS owner, name, updated_at,
              SHA2(contents, 256) AS checksum FROM files ORDER BY id`),
    histories: await rowsOf(sql,
      `SELECT id, ${await owner('histories')} AS owner, filename, deleted_at
         FROM histories ORDER BY id`),
    snapshots: await rowsOf(sql,
      'SELECT id, history_id, taken_at, contents FROM snapshots ORDER BY id'),
    // Which 4.11.0 has no table for.
    documents: (await rowsOf(sql, 'SHOW TABLES LIKE \'documents\'')).length > 0
      ? await rowsOf(sql,
        'SELECT file_id, doc_id, state, stored_at FROM documents ORDER BY file_id')
      : [],
  }
}

afterEach(async () => {
  vi.restoreAllMocks()
  for (const sql of open.splice(0)) await sql.end().catch(() => undefined)
})

describe.skipIf(DATABASE_URL === undefined)('moving to projects', () => {
  describe.each(DUMPS)('from %s', (dump) => {
    test('puts every file into its owner\'s Scratch, and changes nothing else', async () => {
      const log = vi.spyOn(console, 'log').mockReturnValue()
      const sql = await connectTo(await restore(dump))
      const before = await everything(sql)
      expect(before.files.length).toBeGreaterThan(3)

      await moveToProjects(sql)
      expect(await isByAccount(sql, 'files')).toBe(false)
      expect(await isByAccount(sql, 'histories')).toBe(false)
      expect(await everything(sql)).toEqual(before)
      expect(await rowsOf(sql, 'SELECT id FROM user ORDER BY id'))
        .toEqual(await rowsOf(sql, 'SELECT scratch_of AS id FROM projects ORDER BY 1'))
      expect(await rowsOf(sql, 'SHOW TABLES LIKE \'file\\_%\'')).toEqual([])
      expect(log).toHaveBeenCalled()

      // A second time, as at each start of a server, it has nothing to change.
      const projects = await rowsOf(sql, 'SELECT * FROM projects')
      const statements: string[] = []
      await moveToProjects(watched(sql, (statement) => statements.push(statement)))
      expect(statements.filter((each) => /ALTER|UPDATE|DROP/.test(each))).toEqual([])
      expect(await rowsOf(sql, 'SELECT * FROM projects')).toEqual(projects)
    })

    test('leaves the tables as a new server makes them', async () => {
      vi.spyOn(console, 'log').mockReturnValue()
      const [old, fresh] = await Promise.all([
        restore(dump),
        makeDatabase(`fresh_${DUMPS.indexOf(dump)}`, 'CREATE TABLE user (id VARCHAR(36) PRIMARY KEY)'),
      ])
      const tables = [...SCHEMA.matchAll(/CREATE TABLE IF NOT EXISTS (\w+)/g)].map(([, name]) => name)
      const [migrated, made] = await Promise.all([old, fresh].map(async (url) => {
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

    test('goes on wherever it was stopped', async () => {
      vi.spyOn(console, 'log').mockReturnValue()
      let isStopped = true
      let stopAt = 0
      for (; isStopped; stopAt++) {
        const url = await restore(dump)
        const sql = await connectTo(url)
        const before = await everything(sql)
        let count = 0
        isStopped = await moveToProjects(watched(sql, () => {
          if (count++ === stopAt) throw new Error('stopped')
        })).then(() => false, () => true)
        expect(await everything(sql), `stopped at ${stopAt}`).toEqual(before)
        if ((await versionOf(sql)).version === 1) {
          // Then the scripts start the older server again.
          expect(await isByAccount(sql, 'files'), `stopped at ${stopAt}`).toBe(true)
          expect(await isByAccount(sql, 'histories'), `stopped at ${stopAt}`).toBe(true)
        }
        await sql.end()

        const again = await connectTo(url)
        await moveToProjects(again)
        expect(await isByAccount(again, 'files')).toBe(false)
        expect(await isByAccount(again, 'histories')).toBe(false)
        expect(await everything(again), `stopped at ${stopAt}, and run again`).toEqual(before)
      }
      expect(stopAt).toBeGreaterThan(10)
    }, 120_000)

    test('keeps what an older server saves meanwhile, for new accounts too', async () => {
      vi.spyOn(console, 'log').mockReturnValue()
      const url = await restore(dump)
      const [sql, old] = [await connectTo(url), await connectTo(url)]
      const saved: string[] = []
      let count = 0
      const saving = watched(sql, async () => {
        const id = `new-${count++}`
        await old.query(
          `INSERT INTO user (id, name, email, emailVerified, createdAt, updatedAt)
           VALUES (?, ?, ?, 1, NOW(), NOW())`, [id, id, id])
        await old.query(
          `INSERT INTO files (user_id, name, contents, updated_at)
           VALUES (?, 'a.scm', 'x', NOW(3))`, [id],
        ).then(() => saved.push(id), () => undefined)
      })
      // Whoever deploys sees it fail, since that never ends, and stops the server.
      await expect(moveToProjects(saving)).rejects.toThrow()
      expect(await isByAccount(sql, 'files')).toBe(true)
      await moveToProjects(sql)

      expect(saved.length).toBeGreaterThan(5)
      const { files } = await everything(sql)
      expect(files.filter(({ name }) => name === 'a.scm').map(({ owner }) => owner as string))
        .toEqual(saved)
    })
  })

  test('takes in what an older server saved just before it was stopped', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    const sql = await connectTo(await restore(DUMPS[1]))
    let isSaved = false
    await moveToProjects(watched(sql, async (statement) => {
      if (isSaved || !statement.includes('COUNT(*) FROM files LEFT JOIN')) return
      isSaved = true
      await sql.query(
        `INSERT INTO user (id, name, email, emailVerified, createdAt, updatedAt)
         VALUES ('new', 'new', 'new', 1, NOW(), NOW());
         INSERT INTO files (user_id, name, contents, updated_at)
         VALUES ('new', 'a.scm', 'x', NOW(3))`)
    }))
    const { files } = await everything(sql)
    expect(files.find(({ name }) => name === 'a.scm')).toMatchObject({ owner: 'new' })
  })

  test('happens once when several servers start together', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    const url = await restore(DUMPS[1])
    const before = await everything(await connectTo(url))
    await Promise.all([applySchema(url), applySchema(url), applySchema(url)])
    expect(await everything(await connectTo(url))).toEqual(before)
  })

  test('stops before anyone gets the file of someone else', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    const sql = await connectTo(await restore(DUMPS[1]))
    const [ada, grace] = ['ada', 'grace'].map((name) =>
      `(SELECT id FROM user WHERE email = '${name}@example.edu')`)
    const spoilt = watched(sql, async (statement) => {
      if (!statement.includes('COUNT(*) FROM files LEFT JOIN')) return
      await sql.query(
        `UPDATE files SET project_id = (SELECT id FROM projects WHERE scratch_of = ${grace})
          WHERE name = 'picture.png' AND user_id = ${ada}`)
    })
    await expect(moveToProjects(spoilt)).rejects.toThrow('1 rows of files')
    expect(await isByAccount(sql, 'files')).toBe(true)
    expect((await versionOf(sql)).version).toBe(1)
  })

  test('moves no files if a history cannot be moved', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    const sql = await connectTo(await restore(DUMPS[1]))
    await sql.query(
      `SET foreign_key_checks = 0;
       INSERT INTO histories (user_id, filename) VALUES ('nobody', 'a.scm');
       SET foreign_key_checks = 1`)
    await expect(moveToProjects(sql)).rejects.toThrow('1 rows of histories')
    expect(await isByAccount(sql, 'files')).toBe(true)
    expect((await versionOf(sql)).version).toBe(1)
  })

  test('says what went wrong when the connection breaks', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    let isBroken = false
    const breaking = watched(await connectTo(await restore(DUMPS[1])), (statement) => {
      if (isBroken) throw new Error('There is no connection')
      isBroken = statement.includes('ADD UNIQUE KEY')
      if (isBroken) throw new Error('The connection broke')
    })
    await expect(moveToProjects(breaking)).rejects.toThrow('The connection broke')
  })

  test('refuses tables that are neither old nor new', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    const sql = await connectTo(await restore(DUMPS[1]))
    await moveToProjects(sql)
    await sql.query(
      `ALTER TABLE histories ADD COLUMN user_id VARCHAR(36) NULL;
       UPDATE schema_versions SET finished_at = NULL`)
    await expect(moveToProjects(sql)).rejects.toThrow('The table histories is neither')
  })
})

/** @returns what the command `docker` answers */
const docker = (...args: string[]) =>
  execFileSync('docker', args, { encoding: 'utf-8', stdio: 'pipe' }).trim()

/** A MariaDB that a test may break. */
describe.skipIf(DATABASE_URL === undefined)('moving to projects, in a MariaDB', () => {
  let container = ''

  /** Starts one, with many files besides those of a dump. */
  async function startMariaDb(...options: string[]): Promise<string> {
    const [image] = /mariadb:[\d.]+/.exec(here('../../docker-compose.yml')) ?? []
    const port = await freePort()
    container = docker('run', '--detach', '--publish', `127.0.0.1:${port}:3306`,
      '--env', 'MARIADB_ROOT_PASSWORD=test', '--env', 'MARIADB_DATABASE=scamper',
      ...options, image ?? '')
    const url = `mysql://root:test@127.0.0.1:${port}/scamper`
    const sql = await connectWhenReady(url)
    await sql.query(here(DUMPS[1]))
    await sql.query(
      `INSERT INTO files (user_id, name, contents, updated_at)
       SELECT user.id, CONCAT('small/', seq), CONCAT('(display ', seq, ')'), NOW(3)
         FROM user JOIN seq_1_to_20000;
       INSERT INTO files (user_id, name, contents, updated_at)
       SELECT user.id, CONCAT('large/', seq), REPEAT(MD5(seq), 32000), NOW(3)
         FROM user JOIN seq_1_to_50`)
    return url
  }

  const connectWhenReady = (url: string) =>
    vi.waitFor(() => connectTo(url), { timeout: 60_000, interval: 250 })

  afterEach(() => { docker('rm', '--force', '--volumes', container) })

  test('that is killed at the two long statements', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    const url = await startMariaDb()
    let sql = await connectWhenReady(url)
    const before = await everything(sql)

    for (const statement of [/^\s*UPDATE files/, /^\s*ALTER TABLE files\s+MODIFY/]) {
      const isKilled = moveToProjects(watched(sql, (next) => {
        if (statement.test(next)) setTimeout(() => docker('kill', container), 0)
      })).then(() => false, () => true)
      expect(await isKilled, statement.source).toBe(true)
      docker('start', container)
      sql = await connectWhenReady(url)
      expect(await isByAccount(sql, 'files')).toBe(true)
      expect(await everything(sql)).toEqual(before)
    }

    await moveToProjects(sql)
    expect(await isByAccount(sql, 'files')).toBe(false)
    expect(await everything(sql)).toEqual(before)
  }, 180_000)

  test('whose disk is too small', async () => {
    vi.spyOn(console, 'log').mockReturnValue()
    const sql = await connectWhenReady(
      await startMariaDb('--tmpfs', '/var/lib/mysql:size=900m'))
    const before = await everything(sql)
    // All but 60 MB, where files needs 150.
    docker('exec', container, 'sh', '-c',
      'head -c $(( ($(df -Pm /var/lib/mysql | awk \'NR == 2 { print $4 }\') - 60) * 1048576 )) \
         /dev/zero > /var/lib/mysql/filler')

    await expect(moveToProjects(sql)).rejects.toThrow('full')
    expect(await isByAccount(sql, 'files')).toBe(true)
    expect(await isByAccount(sql, 'histories')).toBe(true)
    expect(await everything(sql)).toEqual(before)

    docker('exec', container, 'rm', '/var/lib/mysql/filler')
    await moveToProjects(sql)
    expect(await isByAccount(sql, 'files')).toBe(false)
    expect(await everything(sql)).toEqual(before)
  }, 180_000)
})
