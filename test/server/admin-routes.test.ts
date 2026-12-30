// @vitest-environment node

// What administrators ask for (#920), in memory and against a real MariaDB (which is
// skipped without one, see mariadb-stores.test.ts), and the log that part of it is from.

import { execFileSync } from 'node:child_process'
import { Readable } from 'node:stream'
import { text } from 'node:stream/consumers'
import { inspect } from 'node:util'

import type { ResultSetHeader, RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { version } from '../../server/package.json'
import { API_ROOT, route, type Stores } from '../../server/src/api'
import type { Auth } from '../../server/src/auth'
import { EventLog } from '../../server/src/event-log'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import { ProjectGone } from '../../server/src/stores'
import type {
  AccountDetail,
  AccountEntry,
  AccountProject,
  EventKind,
  LogEntry,
  Overview,
} from '../../src/fs/admin'
import type { FileEntry } from '../../src/fs/fs'
import { DATABASE_URL, databaseWithAccounts } from './database'
import { ORIGIN, SECRET } from './memory-auth'

const NEW = { name: 'Cleo Marsh', email: 'cleo@example.edu' }
/** That of Root. */
const PASSWORD = 'the-password-of-root'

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
  ['PUT', '/admin/accounts/ada/email', { email: 'ada@example.edu' }],
  ['GET', '/admin/accounts/ada/projects'],
  ['GET', '/admin/accounts/ada/projects/essay/fs/files'],
  ['GET', '/admin/accounts/ada/projects/essay/fs/files/a.scm'],
  ['POST', '/admin/accounts/ada/zip'],
  ['GET', '/admin/log'],
  ['GET', '/admin/overview'],
  ['POST', '/admin/database/copy', { password: PASSWORD }],
  ['PUT', '/admin/notice', { text: 'Down on Friday' }],
  ['DELETE', '/admin/notice'],
]

const MADE = '2026-08-01T00:00:00.000Z'

let url: string
let sql: SqlPool
let auth: Auth
/** What the database has for {@link PASSWORD}. */
let hash: string
/** The ids of those whose pages were checked after their sessions had ended. */
let signedOut: string[]

const idOf = (someone: LogEntry['actor']) =>
  someone === 'script' ? someone : someone?.id ?? null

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

async function openDatabase() {
  ({ url, sql, auth } = await databaseWithAccounts('admin_routes'))
  hash = await (await auth.$context).password.hash(PASSWORD)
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
    /** The copies of the database that were begun. */
    let begun: Readable[]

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
        await run(`INSERT INTO account (id, accountId, providerId, userId, password, updatedAt)
                   VALUES ("root", "root", "credential", "root", ?, NOW())`, hash)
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
        memory.accounts.passwords.set('root', PASSWORD)
        stores = memory
      }
      begun = []
      stores.copies = {
        begin() {
          const copy = Readable.from(['all of it'])
          begun.push(copy)
          return Promise.resolve(copy)
        },
      }
    })

    const send = (
      method: string, path: string, userId: string | null, body?: unknown,
      isFromSite: boolean | 'does not say' = true,
    ) => route({
      method, path: API_ROOT + path, body, now: new Date(), userId,
      isFromSite: isFromSite === 'does not say' ? undefined : isFromSite,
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

    /** @returns what the log has of these kinds, the first first, or of all */
    async function noted(...kinds: EventKind[]): Promise<object[]> {
      const { entries } = await stores.log.list({ kinds: kinds.length === 0 ? undefined : kinds })
      return entries.reverse().map(({ kind, actor, subject, name, detail }) => {
        const said = { kind, actorId: idOf(actor), subjectId: idOf(subject), name, detail }
        return Object.fromEntries(Object.entries(said).filter(([, value]) => value !== null))
      })
    }

    describe.each(ROUTES)('%s %s', (method, path, body) => {
      beforeEach(() => makeProject('essay', 'ada', ['a.scm'], []))

      test('is for administrators', async () => {
        await ask(method, path, body)
      })

      test('refuses everyone else, says nothing, and does nothing', async () => {
        const before = [await listed(), await noted()]
        const refused = { status: 403, body: { error: 'Only an administrator can do that' } }
        expect(await send(method, path, 'ada', body)).toEqual(refused)
        expect(await send(method, path, 'hart', body)).toEqual(refused)
        expect((await send(method, path, null, body)).status).toBe(401)
        expect([await listed(), await noted()]).toEqual(before)
        expect([signedOut, begun]).toEqual([[], []])
      })

      // An administrator who visits it sends their cookie along.
      test.skipIf(method === 'GET')('refuses anything but a page of this site', async () => {
        const before = [await listed(), await noted()]
        for (const isFromSite of [false, 'does not say'] as const) {
          expect((await send(method, path, 'root', body, isFromSite)).status).toBe(403)
        }
        expect([await listed(), await noted()]).toEqual(before)
        expect([signedOut, begun]).toEqual([[], []])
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
        ['POST', '/admin/accounts/ada/email', 405],
        ['GET', '/admin/accounts/ada/zip', 405],
        ['POST', '/admin/accounts/ada/projects', 405],
        ['GET', '/admin/accounts/ada/projects/essay', 404],
        ['DELETE', '/admin/accounts/ada/projects/essay', 404],
        ['GET', '/admin/accounts/ada/projects/essay/history', 404],
        ['PUT', '/admin/accounts/ada/projects/essay/fs/files/a.scm', 405],
        ['DELETE', '/admin/accounts/ada/projects/essay/fs/files/a.scm', 405],
        ['GET', '/admin/accounts/ada/projects/essay/fs/files/a.scm/more', 404],
        ['DELETE', '/admin/log', 405],
        ['GET', '/admin/log/1', 404],
        ['POST', '/admin/overview', 405],
        ['GET', '/admin/database', 404],
        ['GET', '/admin/database/copy', 405],
        ['GET', '/admin/notice', 405],
      ] as const) {
        expect((await send(method, path, 'hart')).status, path).toBe(403)
        expect((await send(method, path, 'root')).status, path).toBe(status)
      }
    })

    test('the overview counts what there is', async () => {
      const projectId = await stores.projects.scratchOf('ada')
      for (const name of ['a.scm', 'b.scm']) {
        await stores.documents.write({ projectId, name }, new Uint8Array(3), undefined, 'ada')
      }
      for (const contents of ['one', 'two', 'three']) {
        await stores.history.record(projectId, 'gone.scm', contents, new Date(), true)
      }
      const { startedAt, ...overview } = await ask<Overview>('GET', '/admin/overview')
      expect(overview).toMatchObject(
        { version, accounts: 4, files: 2, versions: 5, people: 0 })
      expect(overview.database === null).toBe(!isMariaDb)
      expect(Date.parse(startedAt)).toBeLessThanOrEqual(Date.now())

      stores.peopleHere = () => 7
      expect(await ask('GET', '/admin/overview')).toMatchObject({ people: 7 })
    })

    describe('a copy of the database', () => {
      const copy = (password?: unknown) =>
        send('POST', '/admin/database/copy', 'root', { password })

      test('is for an administrator who types their password, and is noted', async () => {
        const { status, gzip, body } = await copy(PASSWORD)
        expect([status, body]).toEqual([200, undefined])
        expect(gzip && await text(gzip)).toBe('all of it')
        expect(await noted()).toEqual([{ kind: 'database-copied', actorId: 'root' }])
      })

      test('is not made for anyone else at their computer', async () => {
        const wrong = { status: 400, body: { error: 'That is not your password.' } }
        expect(await copy('the-password-of-ada')).toEqual(wrong)
        expect(await copy('')).toEqual(wrong)
        for (const password of [undefined, null, 1, [PASSWORD]]) {
          expect((await copy(password)).status).toBe(400)
        }
        // Who has none.
        if (isMariaDb) await run('DELETE FROM account')
        else (stores as ReturnType<typeof memoryStores>).accounts.passwords.clear()
        expect(await copy(PASSWORD)).toEqual(wrong)
        expect([begun, await noted()]).toEqual([[], []])
      })

      test('is refused while there is another one, or no database', async () => {
        stores.copies = { begin: () => Promise.resolve(undefined) }
        expect((await copy(PASSWORD)).status).toBe(409)
        delete stores.copies
        expect(await copy(PASSWORD))
          .toEqual({ status: 409, body: { error: 'This server has no database' } })
        expect(await noted()).toEqual([])
      })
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
        expect(await send('PUT', `/admin/accounts/${id}/email`, 'root', { email: NEW.email }))
          .toEqual(refused)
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

    test.skipIf(!isMariaDb)('an account is made also if others get in the way', async () => {
      const { internalAdapter } = await auth.$context
      const create = vi.spyOn(internalAdapter, 'createUser')
        .mockRejectedValueOnce(Object.assign(new Error('Deadlock found'), { errno: 1213 }))
      await ask('POST', '/admin/accounts', NEW)
      expect(create).toHaveBeenCalledTimes(2)
      create.mockRestore()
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
        { name: 'ada', files: 1, projects: 1, size: 3, histories: 2, snapshots: 4, sessions: 0 })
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

    test('an address can be changed to one that is good and free', async () => {
      const change = (email: unknown) =>
        send('PUT', '/admin/accounts/ada/email', 'root', { email })
      await ask('POST', '/admin/accounts', NEW)
      const existingId = (await listed()).find(({ email }) => email === NEW.email)?.id
      expect(await change('CLEO@example.edu ')).toEqual({
        status: 409,
        body: { error: 'There is already an account for cleo@example.edu.', existingId },
      })
      for (const email of [undefined, 1, '', 'ada', `${'x'.repeat(250)}@example.edu`]) {
        expect(await change(email)).toEqual(
          { status: 400, body: { error: 'That is not an email address.' } })
      }
      expect((await describeAccount('ada')).email).toBe('ada')
      expect(await noted('changed-address')).toEqual([])

      await ask('PUT', '/admin/accounts/ada/email', { email: ' Ada@Example.edu' })
      expect(await describeAccount('ada')).toMatchObject({ name: 'ada', email: 'ada@example.edu' })
      expect(signedOut).toEqual([])
      // Their own is not in their way, and is no news.
      await ask('PUT', '/admin/accounts/ada/email', { email: 'ADA@example.edu' })
      expect(await noted('changed-address')).toEqual(
        [{ kind: 'changed-address', actorId: 'root', subjectId: 'ada', detail: 'ada' }])
      // The one from before is free.
      await ask('PUT', '/admin/accounts/ada/email', { email: 'ada.l@example.edu' })
      await ask('POST', '/admin/accounts', { name: 'Ada Byron', email: 'ada@example.edu' })
      expect((await listed()).map(({ name, email }) => `${name} ${email}`)).toEqual(
        expect.arrayContaining(['ada ada.l@example.edu', 'Ada Byron ada@example.edu']))
    })

    describe("someone's projects", () => {
      const READ_ONLY = '/admin/accounts/ada/projects'
      const read = async (path: string) => {
        const { status, bytes } = await send('GET', READ_ONLY + path, 'root')
        return status === 200 ? new TextDecoder().decode(bytes) : status
      }
      const LOOKED = {
        kind: 'looked-at-project', actorId: 'root', subjectId: 'ada', name: 'The essay',
      }
      const looks = () => noted('looked-at-project', 'took-files')

      beforeEach(async () => {
        vi.useFakeTimers({ toFake: ['Date'] })
        await makeProject('essay', 'ada', ['a.scm', 'sub/ü &?.scm', 'old/.folder'], ['ben', 'hart'])
        await makeProject('notes', 'ben', ['d.scm'], ['ada'])
      })
      afterEach(() => { vi.useRealTimers() })

      const wait = (minutes: number) => { vi.setSystemTime(Date.now() + minutes * 60_000) }

      test('are those that they own, with who else has them, and no links', async () => {
        const scratch = await stores.projects.scratchOf('ada')
        const lab = await stores.labs.create('hart', 'Lab 3', null)
        const started = await stores.labs.start('ada', lab?.link ?? '')
        const { projects } = await ask<{ projects: AccountProject[] }>('GET', READ_ONLY)
        const byId = Object.fromEntries(projects.map((project) => [project.id, project]))
        expect(Object.keys(byId).sort()).toEqual(['essay', scratch, started?.id].sort())
        expect(byId.essay).toMatchObject({
          name: 'The essay',
          files: 2,
          members: [{ name: 'ben', access: 'edit' }, { name: 'hart', access: 'edit' }],
        })
        expect(byId[scratch]).toMatchObject({ isScratch: true, files: 0, members: [] })
        expect(byId[started?.id ?? '']).toMatchObject(
          { lab: { name: 'Lab 3', instructors: ['hart'] } })
        const { links } = await stores.shares.sharingOf('essay')
        expect(links.edit).toBeTruthy()
        for (const secret of [links.edit, lab?.link]) {
          expect(JSON.stringify(projects)).not.toContain(secret)
        }
        expect(await looks()).toEqual([])
      })

      test('are noted once an hour for each that one looks at, and not for each file', async () => {
        await makeProject('poem', 'ada', ['d.scm'], [])
        const look = async () => {
          const { files } = await ask<{ files: FileEntry[] }>(
            'GET', `${READ_ONLY}/essay/fs/files`)
          expect(files.map(({ name }) => name).sort())
            .toEqual(['a.scm', 'old/.folder', 'sub/ü &?.scm'])
          expect(await read(`/essay/fs/files/${encodeURIComponent('sub/ü &?.scm')}`))
            .toBe('\0\0\0')
        }
        await look()
        wait(59)
        await look()
        expect(await looks()).toEqual([LOOKED])
        expect(await read('/poem/fs/files/d.scm')).toBe('\0\0\0')
        expect(await looks()).toEqual([LOOKED, { ...LOOKED, name: 'The poem' }])
        // An hour after the one that is noted, and not after the last.
        wait(1)
        await look()
        expect(await looks()).toEqual([LOOKED, { ...LOOKED, name: 'The poem' }, LOOKED])
      })

      test('are noted once for someone who asks for several files at once', async () => {
        await Promise.all(['a.scm', 'old%2F.folder', 'nothing.scm'].map((name) =>
          read(`/essay/fs/files/${name}`)))
        expect(await looks()).toEqual([LOOKED])
      })

      test('are noted for each administrator who looks', async () => {
        if (isMariaDb) await run('INSERT INTO administrators (user_id) VALUES ("hart")')
        else (stores as ReturnType<typeof memoryStores>).accounts.administrators.add('hart')
        for (const userId of ['root', 'hart', 'root', 'hart']) {
          expect((await send('GET', `${READ_ONLY}/essay/fs/files`, userId)).status).toBe(200)
        }
        expect(await looks()).toEqual([LOOKED, { ...LOOKED, actorId: 'hart' }])
      })

      test('are noted once for a zip of all, which has the files then', async () => {
        const { projects } = await ask<{ projects: AccountProject[] }>(
          'POST', '/admin/accounts/ada/zip')
        expect(projects.map(({ id }) => id)).toEqual(['essay'])
        await ask('GET', `${READ_ONLY}/essay/fs/files`)
        await read('/essay/fs/files/a.scm')
        expect(await looks()).toEqual([{ kind: 'took-files', actorId: 'root', subjectId: 'ada' }])
      })

      test('are only found below the account that owns them, while it does', async () => {
        const missing = { status: 404, body: { error: 'That is not there any more' } }
        const tryAll = async (id: string) => {
          expect(await send('GET', `${READ_ONLY}/${id}/fs/files`, 'root')).toEqual(missing)
          expect(await send('GET', `${READ_ONLY}/${id}/fs/files/d.scm`, 'root')).toEqual(missing)
        }
        // Ben's, which Ada may edit, and one that nobody has.
        await tryAll('notes')
        await tryAll('nothing')
        expect(await looks()).toEqual([])
        await makeProject('poem', 'ada', ['d.scm'], [])
        expect(await read('/poem/fs/files/nothing.scm')).toBe(404)
        await stores.projects.remove('poem')
        await tryAll('poem')
      })

      test('are no nearer to an administrator anywhere else', async () => {
        await ask('GET', `${READ_ONLY}/essay/fs/files`)
        expect(await stores.projects.roleOf('root', 'essay')).toBeUndefined()
        expect((await stores.projects.list('root')).map(({ id }) => id)).not.toContain('essay')
        for (const [method, path] of [
          ['GET', '/projects/essay'],
          ['GET', '/projects/essay/fs/files'],
          ['GET', '/projects/essay/fs/files/a.scm'],
        ]) expect((await send(method, path, 'root')).status, path).toBe(404)
      })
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

describe.skipIf(DATABASE_URL === undefined)('the overview of a database', () => {
  beforeAll(openDatabase)
  beforeEach(emptyTables)
  afterAll(async () => { await sql.end() })

  test('has its size, and the last backup that the scripts have made', async () => {
    await insertAccount('ada')
    const { census } = mariaDbStores(sql, auth)
    const { database } = await census()
    expect(database?.size).toBeGreaterThan(100_000)
    expect(database?.backupAt).toBeNull()

    const insertEvent = (kind: string, at: string, actorId: string | null) =>
      run('INSERT INTO events (at, kind, actor_id, by_script) VALUES (?, ?, ?, ?)',
        at, kind, actorId, actorId === null)
    await insertEvent('database-dumped', '2026-12-02 03:00', null)
    await insertEvent('database-dumped', '2026-12-01 03:00', null)
    // Neither of which is one.
    await insertEvent('database-copied', '2026-12-03', 'ada')
    await insertEvent('account-added', '2026-12-04', null)
    expect((await census()).database?.backupAt).toBe('2026-12-02T03:00:00.000Z')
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

  // Each keeps a row that deleting waits for (#986).
  test('is deleted while its owner makes one copy after the other', async () => {
    const files = Array.from({ length: 100 }, (_, i) => `${i.toString()}.scm`)
      .map((name) => ({ name, as: name, isMoved: false }))
    // Each from another one, so that these do not wait for each other anyway.
    const essays = Array.from({ length: 20 }, (_, i) => `essay ${i.toString()}`)
    for (const essay of essays) {
      await stores.projects.create({ id: essay, ownerId: id, name: essay })
      await sql.query('INSERT INTO files (project_id, name, contents, updated_at) VALUES ?',
        [files.map(({ name }) => [essay, name, 'one', '2026-08-01'])])
    }
    const copies = essays.map((from) =>
      stores.documents.createProject({ ownerId: id, name: 'Copy' }, { from, files })
        .then(() => true, (error: unknown) => {
          expect(error).toBeInstanceOf(ProjectGone)
          return false
        }))
    expect(await copies[0]).toBe(true)
    await send('DELETE', `/${id}`)
    // Those that were still to come are not made any more.
    expect((await Promise.all(copies)).at(-1)).toBe(false)
    const [projects] = await sql.query<RowDataPacket[]>('SELECT 1 FROM projects')
    expect(projects).toEqual([])
  })

  test('has their owner sign in with a new address, and stay signed in until then', async () => {
    await send('PUT', `/${id}/email`, { email: 'Cleo.Marsh@example.edu' })
    expect(await stores.accounts.describe(id)).toMatchObject(
      { email: 'cleo.marsh@example.edu', sessions: 1 })
    expect(signedOut).toEqual([])
    expect(await signIn(NEW.email, password)).toBe(false)
    expect(await signIn('cleo.marsh@example.edu', password)).toBe(true)
  })

  test('gets a new address from the script, which notes that if it is another', async () => {
    const chemail = (from: string, to: string) => execFileSync(
      process.execPath, ['--import', 'tsx', 'server/src/admin.ts', 'chemail', from, to], {
        env: {
          ...process.env, DATABASE_URL: url, BETTER_AUTH_SECRET: SECRET, BETTER_AUTH_URL: ORIGIN,
        },
        encoding: 'utf-8',
      })
    expect(chemail(NEW.email, 'Cleo@example.edu')).toBe(
      'They sign in as cleo@example.edu already.\n')
    expect(chemail(NEW.email, 'cleo.marsh@example.edu')).toContain(
      'Whoever was cleo@example.edu signs in as cleo.marsh@example.edu from now on')
    expect(await signIn('cleo.marsh@example.edu', password)).toBe(true)
    const [rows] = await sql.query<RowDataPacket[]>(
      'SELECT subject_id, by_script, detail FROM events WHERE kind = "changed-address"')
    expect(rows).toEqual([{ subject_id: id, by_script: 1, detail: NEW.email }])
  }, 30_000)

  test('keeps its address if someone else gets the new one at the same moment', async () => {
    const { internalAdapter } = await auth.$context
    const updateUser = internalAdapter.updateUser.bind(internalAdapter)
    vi.spyOn(internalAdapter, 'updateUser').mockImplementationOnce(async (id, data) => {
      await insertAccount('dan')
      await run('UPDATE user SET email = "dan@example.edu" WHERE id = "dan"')
      return updateUser<never>(id, data)
    })
    expect(await send('PUT', `/${id}/email`, { email: 'dan@example.edu' })).toEqual(
      { error: 'There is already an account for dan@example.edu.', existingId: 'dan' })
    expect(await signIn(NEW.email, password)).toBe(true)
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
    await send('PUT', `/${id}/instructor`)
    await send(method, `/${id}${path}`)
    expect(signedOut).toEqual([`${id}: 0`])
    expect(await signIn(NEW.email, password)).toBe(path !== '')
  })

  test('ends them the next time, if that did not work at once', async () => {
    await send('PUT', `/${id}/instructor`)
    const { internalAdapter } = await auth.$context
    vi.spyOn(internalAdapter, 'deleteUserSessions').mockRejectedValueOnce(new Error('No connection'))
    const end = () => stores.accounts.setInstructor(id, false, 'root')
    await expect(end()).rejects.toThrow('No connection')
    await end()
    expect(signedOut).toEqual([`${id}: 0`])
    expect(await stores.accounts.describe(id)).toMatchObject({ isInstructor: false, sessions: 0 })
  })

  // Nor does anything else sign one out, except for a script (#996).
  test.each([
    ['an administrator', true],
    ['someone who does not run labs anyway', false],
  ])('ends no session of %s who may not run labs', async (_, isAdministrator) => {
    if (isAdministrator) {
      await run('INSERT INTO administrators (user_id) VALUES (?)', [id])
      await send('PUT', `/${id}/instructor`)
    }
    await run('DELETE FROM events')
    await send('DELETE', `/${id}/instructor`)
    expect(await stores.accounts.describe(id)).toMatchObject({ isInstructor: false, sessions: 1 })
    expect(signedOut).toEqual([])
    const [events] = await sql.query<RowDataPacket[]>('SELECT kind FROM events')
    expect(events).toEqual(isAdministrator ? [{ kind: 'instructor-ended' }] : [])
  })

  test('is compared with a few wrong ones, and then one has to wait', async () => {
    for (let i = 0; i < 10; i++) {
      expect(await stores.accounts.hasPassword(id, 'a guess')).toBe(false)
    }
    await expect(stores.accounts.hasPassword(id, password)).rejects.toThrow('Too many wrong')
    // Whoever is not in their account does not have to.
    expect(await stores.accounts.hasPassword('root', 'a guess')).toBe(false)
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
    await log.note({ kind: 'signed-in', actorId: 'ada' })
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
    await log.note({ kind: 'signed-in', actorId: 'ada' })
    await run('DELETE FROM user WHERE id = "ada"')
    expect(await entries()).toEqual([{ kind: 'signed-in', actor_id: null }])
  })

  test('does not stand in the way of what it cannot note', async () => {
    const error = vi.spyOn(console, 'error').mockReturnValue()
    await log.note({ kind: 'signed-in', actorId: 'nobody' })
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
