// @vitest-environment node

// What administrators ask for (#920), in memory and against a real MariaDB (which is
// skipped without one, see mariadb-stores.test.ts), and the log that part of it is from.

import type { ResultSetHeader, RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { API_ROOT, route, type Stores } from '../../server/src/api'
import { EventLog } from '../../server/src/event-log'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import type { AccountEntry } from '../../src/fs/admin'
import { DATABASE_URL, emptyDatabase } from './database'

/** Every route there is, for administrators only. */
const ROUTES = [
  ['GET', '/admin/accounts'],
]

const MADE = '2026-08-01T00:00:00.000Z'

let sql: SqlPool

const run = async (statement: string, ...values: unknown[]) =>
  (await sql.query<ResultSetHeader>(statement, values))[0]

/** Makes an account in the database. Its id is also its name and address. */
const insertAccount = (id: string, createdAt = MADE) =>
  run('INSERT INTO user (id, name, email, createdAt) VALUES (?, ?, ?, ?)',
    id, id, id, new Date(createdAt))

async function openDatabase() {
  sql = await emptyDatabase('admin_routes', [])
  // As BetterAuth makes them.
  await run('ALTER TABLE user ADD createdAt TIMESTAMP(3) NOT NULL')
  await run(`CREATE TABLE session (
    id INT AUTO_INCREMENT PRIMARY KEY, userId VARCHAR(36) NOT NULL, updatedAt TIMESTAMP(3) NOT NULL)`)
}

async function emptyTables() {
  for (const table of ['projects', 'session', 'events', 'user']) await run(`DELETE FROM ${table}`)
}

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('administrators %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    let stores: Stores

    beforeAll(async () => {
      if (isMariaDb) await openDatabase()
    })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    // Root administers the server, Hart runs labs, and Ada does neither.
    beforeEach(async () => {
      if (isMariaDb) {
        await emptyTables()
        for (const id of ['ada', 'hart', 'root']) await insertAccount(id)
        await run('INSERT INTO instructors (user_id) VALUES ("hart")')
        await run('INSERT INTO administrators (user_id) VALUES ("root")')
        stores = mariaDbStores(sql, true)
      } else {
        const memory = memoryStores(true)
        for (const id of ['ada', 'hart', 'root']) memory.accounts.add(id, { createdAt: MADE })
        memory.projects.instructors.add('hart')
        memory.accounts.administrators.add('root')
        stores = memory
      }
    })

    const send = (method: string, path: string, userId: string | null) =>
      route({ method, path: API_ROOT + path, client: 'test', now: new Date(), userId }, stores)

    describe.each(ROUTES)('%s %s', (method, path) => {
      test('is for administrators', async () => {
        expect((await send(method, path, 'root')).status).toBe(200)
      })

      test('refuses everyone else, and says nothing', async () => {
        const refused = { status: 403, body: { error: 'Only an administrator can do that' } }
        expect(await send(method, path, 'ada')).toEqual(refused)
        expect(await send(method, path, 'hart')).toEqual(refused)
        expect((await send(method, path, null)).status).toBe(401)
      })
    })

    test('whatever else is asked is refused first', async () => {
      for (const [method, path, status] of [
        ['GET', '/admin', 404],
        ['GET', '/admin/nothing', 404],
        ['DELETE', '/admin/accounts', 405],
      ] as const) {
        expect((await send(method, path, 'hart')).status, path).toBe(403)
        expect((await send(method, path, 'root')).status, path).toBe(status)
      }
    })

    test('the list has every account, with its role and how many files it has', async () => {
      const write = (projectId: string, name: string) =>
        stores.documents.write({ projectId, name }, new Uint8Array(3), undefined, 'ada')
      await stores.projects.create({ id: 'other', ownerId: 'ada', name: 'Other' })
      await write(await stores.projects.scratchOf('ada'), 'a.scm')
      await write('other', 'b.scm')
      await write('other', 'c.scm')
      // Hart may see one of them, but it is not his.
      await stores.shares.addLink('other', 'edit')
      const { links } = await stores.shares.sharingOf('other')
      await stores.shares.follow('hart', links.edit ?? '')

      const nobody = {
        isInstructor: false, isAdministrator: false, createdAt: MADE,
        activeAt: null, isUnused: false, files: 0,
      }
      expect((await send('GET', '/admin/accounts', 'root')).body).toEqual({
        accounts: [
          { ...nobody, id: 'ada', name: 'ada', email: 'ada', files: 3 },
          { ...nobody, id: 'hart', name: 'hart', email: 'hart', isInstructor: true },
          { ...nobody, id: 'root', name: 'root', email: 'root', isAdministrator: true },
        ],
      })
    })
  })
})

describe.skipIf(DATABASE_URL === undefined)('the log', () => {
  let log: EventLog

  beforeAll(openDatabase)
  beforeEach(async () => {
    await emptyTables()
    for (const id of ['ada', 'ben']) await insertAccount(id)
    log = new EventLog(sql)
  })
  afterAll(async () => {
    await sql.end()
  })

  const activityOf = async (id: string): Promise<Pick<AccountEntry, 'activeAt' | 'isUnused'>> => {
    const account = (await mariaDbStores(sql, true).accounts.list()).find((each) => each.id === id)
    if (account === undefined) throw new Error(`No account ${id}`)
    return { activeAt: account.activeAt, isUnused: account.isUnused }
  }

  const entries = async () =>
    (await sql.query<RowDataPacket[]>('SELECT kind, actor_id FROM events ORDER BY id'))[0]

  test('says when someone was last active, by their sign-ins and their sessions', async () => {
    const signIn = (id: string, at: string) =>
      run('INSERT INTO events (at, kind, actor_id) VALUES (?, "signed-in", ?)', at, id)
    const prolong = (id: string, at: string) =>
      run('INSERT INTO session (userId, updatedAt) VALUES (?, ?)', id, at)
    const activeAt = async (id: string) => (await activityOf(id)).activeAt

    // Only a session, as from before there was a log.
    await prolong('ben', '2026-08-02')
    await prolong('ben', '2026-08-03')
    expect(await activeAt('ben')).toBe('2026-08-03T00:00:00.000Z')
    // Someone who has come back since they signed in.
    await signIn('ada', '2026-08-30')
    await signIn('ada', '2026-09-01')
    await prolong('ada', '2026-09-20')
    expect(await activeAt('ada')).toBe('2026-09-20T00:00:00.000Z')
    // Who then signed out, and left an old session somewhere else.
    await run('DELETE FROM session')
    await prolong('ada', '2026-08-31')
    expect(await activeAt('ada')).toBe('2026-09-01T00:00:00.000Z')

    const before = Date.now()
    await log.note('signed-in', 'ada')
    const now = Date.parse(await activeAt('ada') ?? '')
    expect(now).toBeGreaterThanOrEqual(before)
    expect(now).toBeLessThanOrEqual(Date.now())
  })

  test('tells who never signed in from those of whom it does not know', async () => {
    await insertAccount('cleo', '2026-09-02T00:00:00.000Z')
    expect(await activityOf('cleo')).toEqual({ activeAt: null, isUnused: false })
    await run('INSERT INTO events (at, kind, actor_id) VALUES ("2026-09-01", "signed-in", "ada")')
    expect(await activityOf('cleo')).toEqual({ activeAt: null, isUnused: true })
    expect(await activityOf('ben')).toEqual({ activeAt: null, isUnused: false })
  })

  test('keeps an entry for a year', async () => {
    for (const days of [366, 364]) {
      await run('INSERT INTO events (at, kind) VALUES (UTC_TIMESTAMP(3) - INTERVAL ? DAY, ?)', days, `${days} days`)
    }
    await log.trim()
    expect(await entries()).toEqual([{ kind: '364 days', actor_id: null }])
  })

  test('keeps the entries of an account that is deleted, without whose they were', async () => {
    await log.note('signed-in', 'ada')
    await run('DELETE FROM user WHERE id = "ada"')
    expect(await entries()).toEqual([{ kind: 'signed-in', actor_id: null }])
  })

  test('does not stand in the way of what it cannot note', async () => {
    const error = vi.spyOn(console, 'error').mockReturnValue()
    await log.note('signed-in', 'nobody')
    expect(error).toHaveBeenCalledOnce()
    error.mockRestore()
    expect(await entries()).toEqual([])
  })

  // #862: BetterAuth returns at most 100 accounts unless it is told otherwise.
  test('accounts are listed all, the oldest first', async () => {
    const ids = Array.from({ length: 152 }, (_, i) => `s${i}`)
    // The newest first, so that the order is not the one they are kept in.
    for (const [i, id] of [...ids.entries()].reverse()) {
      await insertAccount(id, new Date(2026, 8, 1, 0, i).toISOString())
    }
    const listed = await mariaDbStores(sql, true).accounts.list()
    expect(listed.map(({ id }) => id)).toEqual(['ada', 'ben', ...ids])
  })
})
