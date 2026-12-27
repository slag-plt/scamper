// @vitest-environment node

// What administrators ask for (#920), in memory and against a real MariaDB (which is
// skipped without one, see mariadb-stores.test.ts), and the log that part of it is from.

import { inspect } from 'node:util'

import { getMigrations } from 'better-auth/db/migration'
import type { ResultSetHeader, RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { API_ROOT, route, type Stores } from '../../server/src/api'
import { authOptions, createAuth, type Auth } from '../../server/src/auth'
import { applySchema, connect } from '../../server/src/db'
import { EventLog } from '../../server/src/event-log'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import type { AccountDetail, AccountEntry } from '../../src/fs/admin'
import { DATABASE_URL, makeDatabase } from './database'
import { ORIGIN } from './memory-auth'

const NEW = { name: 'Cleo Marsh', email: 'cleo@example.edu' }

/** Every route there is, for administrators only. */
const ROUTES: [string, string, object?][] = [
  ['GET', '/admin/accounts'],
  ['POST', '/admin/accounts', NEW],
  ['POST', '/admin/accounts/check', { people: [NEW] }],
  ['POST', '/admin/accounts/deletion', { ids: ['ada'] }],
  ['GET', '/admin/accounts/ada'],
  ['PATCH', '/admin/accounts/ada', { name: 'Ada Lovelace' }],
  ['DELETE', '/admin/accounts/ada'],
  ['POST', '/admin/accounts/ada/password'],
  ['PUT', '/admin/accounts/ada/instructor'],
  ['DELETE', '/admin/accounts/hart/instructor'],
  ['DELETE', '/admin/accounts/ada/sessions'],
]

const MADE = '2026-08-01T00:00:00.000Z'

let sql: SqlPool
let auth: Auth
/** The ids of those whose pages were checked after their sessions had ended. */
let signedOut: string[]

const run = async (statement: string, ...values: unknown[]) =>
  (await sql.query<ResultSetHeader>(statement, values))[0]

/** Makes an account in the database, without a password. Its id is also its name and address. */
const insertAccount = (id: string, createdAt = MADE) =>
  run('INSERT INTO user (id, name, email, emailVerified, createdAt) VALUES (?, ?, ?, 1, ?)',
    id, id, id, new Date(createdAt))

/** Has someone signed in since `updatedAt`. */
const insertSession = (userId: string, updatedAt: string, expiresAt = '2037-01-01') =>
  run(`INSERT INTO session (id, token, userId, updatedAt, expiresAt)
       VALUES (UUID(), UUID(), ?, ?, ?)`, userId, updatedAt, expiresAt)

/** Makes the database as the server's own migrations do, with BetterAuth's tables first. */
async function openDatabase() {
  const url = await makeDatabase('admin_routes', 'SELECT 1')
  const database = connect(url)
  const secret = 'a-secret-that-only-the-tests-use'
  await (await getMigrations(authOptions(database.pool, secret, ORIGIN))).runMigrations()
  await applySchema(url)
  sql = database.sql
  auth = createAuth(database.pool, secret, ORIGIN)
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

    // Root administers the server, Hart runs labs, and Ada and Ben do neither.
    beforeEach(async () => {
      signedOut = []
      if (isMariaDb) {
        await emptyTables()
        for (const id of ['ada', 'ben', 'hart', 'root']) await insertAccount(id)
        await run('INSERT INTO instructors (user_id) VALUES ("hart")')
        await run('INSERT INTO administrators (user_id) VALUES ("root")')
        stores = mariaDbStores(sql, auth, (id) => {
          signedOut.push(id)
          return Promise.resolve()
        })
      } else {
        const memory = memoryStores()
        for (const id of ['ada', 'ben', 'hart', 'root']) {
          memory.accounts.add(id, { createdAt: MADE })
        }
        memory.projects.instructors.add('hart')
        memory.accounts.administrators.add('root')
        stores = memory
      }
    })

    const send = (
      method: string, path: string, userId: string | null, body?: unknown, isFromSite = true,
    ) => route({
      method, path: API_ROOT + path, body, client: 'test', isFromSite, now: new Date(), userId,
    }, stores)

    /** Asks for something as Root, which has to work. @returns the answer */
    async function ask<T>(method: string, path: string, body?: unknown): Promise<T> {
      const reply = await send(method, path, 'root', body)
      expect(reply.status, `${method} ${path}`).toBeLessThan(300)
      return reply.body as T
    }

    const listed = async () =>
      (await ask<{ accounts: AccountEntry[] }>('GET', '/admin/accounts')).accounts

    const describeAccount = (id: string) => ask<AccountDetail>('GET', `/admin/accounts/${id}`)

    describe.each(ROUTES)('%s %s', (method, path, body) => {
      test('is for administrators', async () => {
        await ask(method, path, body)
      })

      test('refuses everyone else, says nothing, and does nothing', async () => {
        const before = await listed()
        const refused = { status: 403, body: { error: 'Only an administrator can do that' } }
        expect(await send(method, path, 'ada', body)).toEqual(refused)
        expect(await send(method, path, 'hart', body)).toEqual(refused)
        expect((await send(method, path, null, body)).status).toBe(401)
        expect(await listed()).toEqual(before)
        expect(signedOut).toEqual([])
      })

      // An administrator who visits it sends their cookie along.
      test.skipIf(method === 'GET')('refuses a page of another site', async () => {
        const before = await listed()
        const reply = await send(method, path, 'root', body, false)
        expect(reply).toEqual(
          { status: 403, body: { error: 'Only a page of this server can ask for that' } })
        expect(await listed()).toEqual(before)
        expect(signedOut).toEqual([])
      })
    })

    test('whatever else is asked is refused first', async () => {
      for (const [method, path, status] of [
        ['GET', '/admin', 404],
        ['GET', '/admin/nothing', 404],
        ['DELETE', '/admin/accounts', 405],
        ['GET', '/admin/accounts/check', 405],
        ['GET', '/admin/accounts/nobody', 404],
        ['PUT', '/admin/accounts/ada', 405],
        ['GET', '/admin/accounts/ada/password', 405],
        ['PUT', '/admin/accounts/ada/administrator', 404],
      ] as const) {
        expect((await send(method, path, 'hart')).status, path).toBe(403)
        expect((await send(method, path, 'root')).status, path).toBe(status)
      }
    })

    test('nobody can make someone an administrator, nor shut one out', async () => {
      await ask('PUT', '/admin/accounts/ada/instructor', { isAdministrator: true })
      await ask('PATCH', '/admin/accounts/ada', { name: 'Ada', isAdministrator: true })
      if (isMariaDb) await run('INSERT INTO administrators (user_id) VALUES ("ben")')
      else (stores as ReturnType<typeof memoryStores>).accounts.administrators.add('ben')

      const refused = {
        status: 409, body: { error: 'Only the scripts on the server do that to an administrator' },
      }
      // Themselves and another one. For the database, those with capitals are the same.
      for (const id of isMariaDb ? ['root', 'ROOT', 'ben'] : ['root', 'ben']) {
        expect(await send('DELETE', `/admin/accounts/${id}`, 'root')).toEqual(refused)
        expect(await send('POST', `/admin/accounts/${id}/password`, 'root')).toEqual(refused)
        expect(await send('DELETE', `/admin/accounts/${id}/sessions`, 'root')).toEqual(refused)
      }
      expect(signedOut).toEqual([])
      await ask('PATCH', '/admin/accounts/ben', { name: 'Ben Ito' })
      await ask('PUT', '/admin/accounts/ben/instructor')
      expect((await listed()).filter(({ isAdministrator }) => isAdministrator).map(({ name }) => name))
        .toEqual(['Ben Ito', 'root'])
    })

    test('people are checked all, before there is an account for any of them', async () => {
      await ask('POST', '/admin/accounts', NEW)
      const people = [
        { name: '', email: 'dan@example.edu' },
        { name: 'Dan', email: 'dan@example.edu' },
        { name: 'Dan again', email: ' DAN@example.edu' },
        { name: 'Cleo', email: 'Cleo@Example.edu ' },
        { name: ' ', email: 'eve@example.edu' },
        { name: 'x'.repeat(101), email: 'eve@example.edu' },
        { name: 'Eve\nadmin: yes', email: 'eve@example.edu' },
        { name: 'Address', email: 'Name' },
        { name: 'Eve', email: `${'x'.repeat(250)}@example.edu` },
      ]
      expect(await ask('POST', '/admin/accounts/check', { people })).toEqual({ problems: [
        'A name has to be 1 to 100 characters long.',
        // Without the first one, he is there once.
        null,
        'dan@example.edu is there twice.',
        'There is already an account for cleo@example.edu.',
        'A name has to be 1 to 100 characters long.',
        'A name has to be 1 to 100 characters long.',
        'A name cannot have line breaks or hidden characters in it.',
        'That is not an email address.',
        'That is not an email address.',
      ] })
      expect(await listed()).toHaveLength(5)
      for (const body of [undefined, null, {}, { people: 'ada' }, { people: [{ name: 'Ada' }] }]) {
        expect((await send('POST', '/admin/accounts/check', 'root', body)).status).toBe(400)
      }
    })

    test('an account is made as the scripts do, once', async () => {
      const make = (body: unknown) => send('POST', '/admin/accounts', 'root', body)
      const { password } = await ask<{ password: string }>(
        'POST', '/admin/accounts', { name: ' Zoë Marsh ', email: 'Zoe@Example.edu' })
      expect(password).toHaveLength(16)
      const made = (await listed()).find(({ name }) => name === 'Zoë Marsh')
      expect(made).toMatchObject(
        { email: 'zoe@example.edu', isInstructor: false, isAdministrator: false, files: 0 })

      // With whose it is, for a page that has not heard of the first time.
      expect(await make({ name: 'Zoe', email: 'zoe@example.edu' })).toEqual({
        status: 409,
        body: {
          error: 'There is already an account for zoe@example.edu.',
          existingId: made?.id,
        },
      })
      for (const body of [undefined, NEW.email, { ...NEW, email: 'cleo' }, { ...NEW, name: '' }]) {
        expect((await make(body)).status).toBe(400)
      }
      // Which `user-list` would print as a row of its own.
      expect(await make({ ...NEW, name: 'Cleo\nroot@example.edu\tRoot' })).toEqual(
        { status: 400, body: { error: 'A name cannot have line breaks or hidden characters in it.' } })
      expect(await listed()).toHaveLength(5)
    })

    test('an account is made once, also if two people ask for it at the same moment', async () => {
      const replies = await Promise.all([1, 2, 3].map(() =>
        send('POST', '/admin/accounts', 'root', NEW)))
      expect(replies.map(({ status }) => status).sort()).toEqual([200, 409, 409])
      const existingId = (await listed()).find(({ email }) => email === NEW.email)?.id
      expect(replies.find(({ status }) => status === 409)?.body).toEqual(
        { error: 'There is already an account for cleo@example.edu.', existingId })
      expect(await listed()).toHaveLength(5)
    })

    test('an account can be renamed, and run labs or not', async () => {
      await ask('PATCH', '/admin/accounts/ada', { name: ' =Ada <b>Lovelace</b> ' })
      expect((await describeAccount('ada')).name).toBe('=Ada <b>Lovelace</b>')
      for (const body of [undefined, {}, { name: ' ' }, { name: 'x'.repeat(101) }, { name: 'a\nb' }]) {
        expect((await send('PATCH', '/admin/accounts/ada', 'root', body)).status).toBe(400)
      }
      const isInstructor = async () => (await describeAccount('ada')).isInstructor
      await ask('PUT', '/admin/accounts/ada/instructor')
      await ask('PUT', '/admin/accounts/ada/instructor')
      expect(await isInstructor()).toBe(true)
      await ask('DELETE', '/admin/accounts/ada/instructor')
      expect(await isInstructor()).toBe(false)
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
          { ...nobody, id: 'ben', name: 'ben', email: 'ben' },
          { ...nobody, id: 'hart', name: 'hart', email: 'hart', isInstructor: true },
          { ...nobody, id: 'root', name: 'root', email: 'root', isAdministrator: true },
        ],
      })
    })

    /** Makes a project of `ownerId` with files, that `others` may edit, in this order. */
    async function makeProject(id: string, ownerId: string, files: string[], others: string[]) {
      await stores.projects.create({ id, ownerId, name: `The ${id}` })
      for (const name of files) {
        const file = { projectId: id, name }
        await stores.documents.write(file, new Uint8Array(3), undefined, ownerId)
        await stores.documents.record(file, 'an older version', new Date(), true, ownerId)
      }
      await stores.shares.addLink(id, 'edit')
      const { links } = await stores.shares.sharingOf(id)
      for (const other of others) await stores.shares.follow(other, links.edit ?? '')
    }

    test('an account is described with all that it has', async () => {
      await makeProject('essay', 'ada', ['a.scm', 'b.scm'], ['ben'])
      await stores.documents.remove({ projectId: 'essay', name: 'b.scm' }, new Date(), 'ada')
      expect(await describeAccount('ada')).toMatchObject(
        { name: 'ada', files: 1, projects: 1, size: 3, histories: 2, snapshots: 2, sessions: 0 })
      expect(await describeAccount('ben')).toMatchObject(
        { files: 0, projects: 0, size: 0, histories: 0, snapshots: 0 })
    })

    test('deleting accounts leaves what others may edit, to the first who stays', async () => {
      await makeProject('essay', 'ada', ['a.scm', 'b.scm'], [])
      await makeProject('lab', 'ada', ['c.scm'], ['ben', 'hart'])
      await makeProject('notes', 'ben', ['d.scm'], ['ada'])
      const deletionOf = (...ids: string[]) =>
        ask('POST', '/admin/accounts/deletion', { ids })
      expect(await deletionOf('ada')).toEqual(
        { projects: 1, files: 2, labs: 0, labStaff: [], staying: [{ name: 'The lab', heir: 'ben' }] })
      expect(await deletionOf('ada', 'ben')).toEqual(
        { projects: 2, files: 3, labs: 0, labStaff: [], staying: [{ name: 'The lab', heir: 'hart' }] })
      for (const body of [undefined, {}, { ids: [] }, { ids: 'ada' }, { ids: [1] }]) {
        expect((await send('POST', '/admin/accounts/deletion', 'root', body)).status).toBe(400)
      }

      await ask('DELETE', '/admin/accounts/ada')
      await ask('DELETE', '/admin/accounts/ben')
      expect((await listed()).map(({ id }) => id)).toEqual(['hart', 'root'])
      expect(await stores.projects.roleOf('hart', 'lab')).toBe('owner')
      expect((await stores.projects.list('hart')).map(({ id }) => id)).toEqual(['lab'])
      expect(await stores.projects.find('ada', 'essay')).toBeUndefined()
      expect((await send('DELETE', '/admin/accounts/ada', 'root')).status).toBe(404)
    })

    test('the labs of an instructor go, and not the projects of their students', async () => {
      const lab = await stores.labs.create('hart', 'Lab 3', null)
      const started = await stores.labs.start('ada', lab?.link ?? '')
      // Two others run it, of whom one does not run labs any more.
      for (const id of ['ada', 'ben']) await ask('PUT', `/admin/accounts/${id}/instructor`)
      for (const id of ['ada', 'ben']) await stores.labs.addStaff(lab?.id ?? '', id)
      await ask('DELETE', '/admin/accounts/ada/instructor')
      const deletionOf = (...ids: string[]) => ask('POST', '/admin/accounts/deletion', { ids })
      expect(await deletionOf('hart'))
        .toEqual({ projects: 0, files: 0, labs: 1, labStaff: ['ben'], staying: [] })
      expect(await deletionOf('hart', 'ben')).toMatchObject({ labs: 1, labStaff: [] })
      const checked = vi.spyOn(stores.documents, 'accessChanged')
      await ask('DELETE', '/admin/accounts/hart')
      expect(await stores.projects.roleOf('ada', started?.id ?? '')).toBe('owner')
      if (isMariaDb) expect(checked.mock.calls).toEqual([[started?.id]])
    })
  })
})

describe.skipIf(DATABASE_URL === undefined)('accounts with a password', () => {
  let stores: Stores
  let id: string
  let password: string

  const signIn = (email: string, password: string) => auth.api
    .signInEmail({ body: { email, password } }).then(() => true, () => false)
  const send = async (method: string, path: string, body?: unknown) => {
    const url = `${API_ROOT}/admin/accounts${path}`
    const request = { method, path: url, body, isFromSite: true, now: new Date(), userId: 'root' }
    return (await route(request, stores)).body as { password: string }
  }

  beforeAll(openDatabase)
  beforeEach(async () => {
    await emptyTables()
    await insertAccount('root')
    await run('INSERT INTO administrators (user_id) VALUES ("root")')
    signedOut = []
    stores = mariaDbStores(sql, auth, async (of) => {
      // By now, so that whoever checks their pages finds none that may stay.
      const [sessions] = await sql.query<RowDataPacket[]>(
        'SELECT 1 FROM session WHERE userId = ?', [of])
      signedOut.push(`${of}: ${sessions.length}`)
    });
    ({ password } = await send('POST', '', NEW))
    id = (await stores.accounts.list()).find(({ email }) => email === NEW.email)?.id ?? ''
    expect(await signIn(NEW.email, password)).toBe(true)
  })
  afterAll(async () => { await sql.end() })

  test('has their owner sign in with it, and with the next one after that', async () => {
    await insertSession(id, '2026-08-01', '2026-08-08')
    expect(await stores.accounts.describe(id)).toMatchObject({ sessions: 1 })
    const next = await send('POST', `/${id}/password`)
    expect(next.password).not.toBe(password)
    expect(signedOut).toEqual([`${id}: 0`])
    expect(await signIn(NEW.email, password)).toBe(false)
    expect(await signIn(NEW.email, next.password)).toBe(true)
  })

  test('is made whole or not at all, and says nothing of a password if it fails', async () => {
    await run(`CREATE TRIGGER failing BEFORE INSERT ON account
               FOR EACH ROW SIGNAL SQLSTATE '45000' SET MESSAGE_TEXT = 'no more accounts'`)
    try {
      const error: unknown = await send('POST', '', { ...NEW, email: 'dan@example.edu' })
        .catch((error: unknown) => error)
      expect(error).toBeInstanceOf(Error)
      const [passwords] = await sql.query<RowDataPacket[]>('SELECT password FROM account')
      expect(passwords[0].password).toMatch(/^[0-9a-f]+:[0-9a-f]+$/)
      // The server's log has this.
      expect(inspect(error)).not.toMatch(/[0-9a-f]{32}/)
      expect(inspect(error)).toContain('no more accounts')
    } finally {
      await run('DROP TRIGGER failing')
    }
    expect(await stores.accounts.list()).toHaveLength(2)
    await send('POST', '', { ...NEW, email: 'dan@example.edu' })
    expect(await stores.accounts.list()).toHaveLength(3)
  })

  test('is deleted with all that goes with it, or not at all', async () => {
    await insertAccount('ben')
    const project = { id: 'essay', ownerId: id, name: 'Essay' }
    await stores.projects.create(project)
    await stores.shares.addLink('essay', 'edit')
    await stores.shares.follow('ben', (await stores.shares.sharingOf('essay')).links.edit ?? '')
    await run(`CREATE TRIGGER failing BEFORE DELETE ON user
               FOR EACH ROW SIGNAL SQLSTATE '45000' SET MESSAGE_TEXT = 'no'`)
    try {
      await expect(send('DELETE', `/${id}`)).rejects.toThrow('no')
    } finally {
      await run('DROP TRIGGER failing')
    }
    expect(await stores.projects.roleOf(id, 'essay')).toBe('owner')
    expect(await signIn(NEW.email, password)).toBe(true)

    await send('DELETE', `/${id}`)
    expect(await stores.projects.roleOf('ben', 'essay')).toBe('owner')
    for (const table of ['account', 'session']) {
      const [rows] = await sql.query<RowDataPacket[]>(`SELECT 1 FROM ${table}`)
      expect(rows, table).toEqual([])
    }
  })

  // As in auth.test.ts, with the times that the database keeps.
  test('lets nobody in who began to sign in before it was reset', async () => {
    const context = await auth.$context
    const { verify } = context.password
    vi.spyOn(context.password, 'verify').mockImplementationOnce(async (typed) => {
      const isRight = await verify(typed)
      await send('POST', `/${id}/password`)
      return isRight
    })
    expect(await signIn(NEW.email, password)).toBe(false)
    expect(await stores.accounts.describe(id)).toMatchObject({ sessions: 0 })
  })

  test.each([
    ['is signed out', 'DELETE', '/sessions'],
    ['may not run labs any more', 'DELETE', '/instructor'],
    ['is deleted', 'DELETE', ''],
  ])('ends all sessions of whoever %s, and closes their pages', async (_, method, path) => {
    await send(method, `/${id}${path}`)
    expect(signedOut).toEqual([`${id}: 0`])
    expect(await signIn(NEW.email, password)).toBe(path !== '')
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
    const account = (await mariaDbStores(sql, auth).accounts.list()).find((each) => each.id === id)
    if (account === undefined) throw new Error(`No account ${id}`)
    return { activeAt: account.activeAt, isUnused: account.isUnused }
  }

  const entries = async () =>
    (await sql.query<RowDataPacket[]>('SELECT kind, actor_id FROM events ORDER BY id'))[0]

  test('says when someone was last active, by their sign-ins and their sessions', async () => {
    const signIn = (id: string, at: string) =>
      run('INSERT INTO events (at, kind, actor_id) VALUES (?, "signed-in", ?)', at, id)
    const activeAt = async (id: string) => (await activityOf(id)).activeAt

    // Only a session, as from before there was a log.
    await insertSession('ben', '2026-08-02')
    await insertSession('ben', '2026-08-03')
    expect(await activeAt('ben')).toBe('2026-08-03T00:00:00.000Z')
    // Someone who has come back since they signed in.
    await signIn('ada', '2026-08-30')
    await signIn('ada', '2026-09-01')
    await insertSession('ada', '2026-09-20')
    expect(await activeAt('ada')).toBe('2026-09-20T00:00:00.000Z')
    // Who then signed out, and left an old session somewhere else.
    await run('DELETE FROM session')
    await insertSession('ada', '2026-08-31')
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
    const listed = await mariaDbStores(sql, auth).accounts.list()
    expect(listed.map(({ id }) => id)).toEqual(['ada', 'ben', ...ids])
  })
})
