// @vitest-environment node

// What the log has of what people do (#920), in memory and against a real MariaDB (which is
// skipped without one, see mariadb-stores.test.ts). Who may see it is admin-routes.test.ts's.

import { execFileSync } from 'node:child_process'

import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { accountOf, createAccount, hasPassword } from '../../server/src/accounts'
import { API_ROOT, route, type Stores } from '../../server/src/api'
import type { Auth } from '../../server/src/auth'
import { MANY_ENTRIES, PART_LENGTH } from '../../server/src/event-log'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import type { EventKind, LogEntry, LogPart } from '../../src/fs/admin'
import type { LabEntry } from '../../src/fs/labs'
import type { Sharing } from '../../src/fs/projects'
import { DATABASE_URL, databaseWithAccounts } from './database'
import { memoryAuth, ORIGIN, SECRET } from './memory-auth'

/** Who did what to whom, with the name and the detail: null for whatever an entry has not. */
type Said = [string | null, EventKind, string | null, string | null, string | null]

let url: string
let sql: SqlPool
let auth: Auth
let stores: Stores

const said = ({ actor, kind, subject, name, detail }: LogEntry): Said =>
  [actor === 'script' ? actor : actor?.id ?? null, kind, subject?.id ?? null, name, detail]

/** @returns the reply to what `userId` asks for */
const send = (userId: string, method: string, path: string, body?: unknown) => {
  const { pathname, searchParams } = new URL(API_ROOT + path, ORIGIN)
  return route({
    method, path: pathname, query: searchParams, body, isFromSite: true,
    now: new Date(), userId,
  }, stores)
}

/** Has `userId` ask for something, which has to work. @returns the answer */
async function ask<T>(userId: string, method: string, path: string, body?: unknown): Promise<T> {
  const reply = await send(userId, method, path, body)
  expect(reply.status, `${method} ${path}: ${JSON.stringify(reply.body)}`).toBeLessThan(300)
  return reply.body as T
}

const list = (query = '') => ask<LogPart>('root', 'GET', `/admin/log${query}`)

/** @returns what the log has, the oldest first */
const log = async () => (await list()).entries.map(said).reverse()

const makeProject = async (userId: string, name: string) =>
  (await ask<{ id: string }>(userId, 'POST', '/projects', { name })).id

/** Has Ada share a project with Ben and Hart. */
async function share() {
  const id = await makeProject('ada', 'Essay')
  const sharing = `/projects/${id}/sharing`
  const link = async (access: 'edit' | 'view') =>
    (await ask<Sharing>('ada', 'PUT', `${sharing}/links/${access}`)).links[access]
  const join = async (userId: string, access: 'edit' | 'view') =>
    ask(userId, 'POST', '/projects/join', { link: await link(access) })

  await join('ben', 'view')
  await join('ben', 'view')
  await join('ben', 'edit')
  await join('ben', 'edit')
  await join('ben', 'view')
  await join('ada', 'edit')
  await join('hart', 'view')
  await ask('ada', 'DELETE', `${sharing}/links/view`)
  await ask('ada', 'DELETE', `${sharing}/links/view`)
  await ask('ben', 'DELETE', `/projects/${id}/membership`)
  await ask('ada', 'DELETE', `${sharing}/members/hart`)
  await ask('ada', 'DELETE', sharing)

  await join('ben', 'edit')
  await join('hart', 'edit')
  await ask('ada', 'DELETE', sharing)
  await link('view')
  await ask('ada', 'DELETE', `/projects/${id}`)
  // Nobody else could have had this one.
  await ask('ada', 'DELETE', `/projects/${await makeProject('ada', 'Diary')}`)
}

const SHARED: Said[] = [
  ['ada', 'link-made', null, 'Essay', 'view'],
  ['ben', 'joined', 'ada', 'Essay', 'view'],
  ['ada', 'link-made', null, 'Essay', 'edit'],
  ['ben', 'joined', 'ada', 'Essay', 'edit'],
  ['hart', 'joined', 'ada', 'Essay', 'view'],
  ['ada', 'link-ended', null, 'Essay', 'view'],
  ['ben', 'left', 'ada', 'Essay', null],
  ['ada', 'link-ended', null, 'Essay', 'edit'],
  ['ada', 'member-removed', 'hart', 'Essay', null],
  ['ada', 'link-made', null, 'Essay', 'edit'],
  ['ben', 'joined', 'ada', 'Essay', 'edit'],
  ['hart', 'joined', 'ada', 'Essay', 'edit'],
  ['ada', 'link-ended', null, 'Essay', 'edit'],
  ['ada', 'member-removed', 'ben', 'Essay', null],
  ['ada', 'member-removed', 'hart', 'Essay', null],
  ['ada', 'link-made', null, 'Essay', 'view'],
  ['ada', 'project-deleted', null, 'Essay', null],
]

/** Has Hart run a lab with Sam and Root, that Ada and Ben start. */
async function runLab() {
  const starter = await makeProject('hart', 'Files for lab 3')
  const { id, link } = await ask<LabEntry>('hart', 'POST', '/labs', { name: 'Lab 3', starter })
  const lab = `/labs/${id}`
  const start = (userId: string) =>
    ask<{ id: string }>(userId, 'POST', '/labs/start', { link })

  for (const email of ['sam', 'sam', 'root']) await ask('hart', 'PUT', `${lab}/staff`, { email })
  await ask('hart', 'DELETE', `${lab}/staff/sam`)
  await ask('hart', 'DELETE', `${lab}/staff/sam`)
  await ask('root', 'DELETE', `${lab}/staff/root`)
  const project = await start('ada')
  expect(await start('ada')).toEqual(project)
  const other = await start('ben')
  await ask('hart', 'PATCH', lab, { name: 'Lab 3b', starter: null })
  await ask('hart', 'PATCH', lab, { name: 'Lab 3b', starter: null })
  await ask('hart', 'PATCH', lab, { starter })
  await ask('hart', 'PATCH', lab, { starter })
  await ask('hart', 'PUT', `${lab}/link`)
  await ask('hart', 'DELETE', `${lab}/link`)
  await ask('hart', 'DELETE', `${lab}/link`)
  await ask('hart', 'DELETE', `/projects/${starter}`)
  await ask('ada', 'DELETE', `/projects/${project.id}/lab`)
  await ask('ada', 'DELETE', `/projects/${project.id}/lab`)
  // Which those who run the lab see.
  await ask('ben', 'DELETE', `/projects/${other.id}`)
  await ask('hart', 'DELETE', lab)
}

const LABS: Said[] = [
  ['hart', 'lab-made', null, 'Lab 3', null],
  ['hart', 'lab-instructor-added', 'sam', 'Lab 3', null],
  ['hart', 'lab-instructor-added', 'root', 'Lab 3', null],
  ['hart', 'lab-instructor-removed', 'sam', 'Lab 3', null],
  ['root', 'lab-left', 'hart', 'Lab 3', null],
  ['ada', 'lab-started', 'hart', 'Lab 3', null],
  ['ben', 'lab-started', 'hart', 'Lab 3', null],
  ['hart', 'lab-starter-removed', null, 'Lab 3', null],
  ['hart', 'lab-renamed', null, 'Lab 3b', 'Lab 3'],
  ['hart', 'lab-starter-changed', null, 'Lab 3b', 'Files for lab 3'],
  ['hart', 'lab-link-renewed', null, 'Lab 3b', null],
  ['hart', 'lab-link-ended', null, 'Lab 3b', null],
  // As the project went that it started with.
  ['hart', 'lab-starter-removed', null, 'Lab 3b', null],
  ['ada', 'lab-project-taken-out', 'hart', 'Lab 3', 'Lab 3b'],
  ['ben', 'project-deleted', null, 'Lab 3', null],
  ['hart', 'lab-deleted', null, 'Lab 3b', null],
]

/** Has Root change accounts. @returns the id of the one that was added */
async function changeAccounts(): Promise<string> {
  const [person, email] = [{ name: 'Cleo', email: 'cleo@example.edu' }, 'cleo.marsh@example.edu']
  await ask('root', 'POST', '/admin/accounts', person)
  const id = (await stores.accounts.list()).find(({ email }) => email === person.email)?.id ?? ''
  const account = `/admin/accounts/${id}`
  await ask('root', 'PATCH', account, { name: ' Cleo Marsh ' })
  await ask('root', 'PATCH', account, { name: 'Cleo Marsh' })
  await ask('root', 'PUT', `${account}/email`, { email })
  await ask('root', 'PUT', `${account}/email`, { email: 'Cleo.Marsh@example.edu' })
  await ask('root', 'POST', `${account}/password`)
  await ask('root', 'PUT', `${account}/instructor`)
  await ask('root', 'PUT', `${account}/instructor`)
  await ask('root', 'DELETE', `${account}/instructor`)
  await ask('root', 'DELETE', `${account}/instructor`)
  await ask('root', 'DELETE', `${account}/sessions`)
  // None of these is done.
  expect((await send('root', 'POST', '/admin/accounts', { ...person, email })).status).toBe(409)
  expect((await send('root', 'PUT', `${account}/email`, { email: '' })).status).toBe(400)
  expect((await send('root', 'PATCH', account, { name: '' })).status).toBe(400)
  expect((await send('root', 'DELETE', '/admin/accounts/root')).status).toBe(409)
  return id
}

const accountsChanged = (id: string): Said[] => [
  ['root', 'account-made', id, null, null],
  ['root', 'account-renamed', id, 'Cleo Marsh', 'Cleo'],
  ['root', 'changed-address', id, null, 'cleo@example.edu'],
  ['root', 'password-reset', id, null, null],
  ['root', 'instructor-made', id, null, null],
  ['root', 'instructor-ended', id, null, null],
  ['root', 'signed-out', id, null, null],
]

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('the log %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    beforeAll(async () => {
      if (isMariaDb) ({ url, sql, auth } = await databaseWithAccounts('log'))
    })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    // Root administers the server, Hart, Sam and Root run labs, and Ada and Ben do neither.
    beforeEach(async () => {
      const [people, instructors] = [['ada', 'ben', 'hart', 'sam', 'root'], ['hart', 'sam', 'root']]
      if (isMariaDb) {
        for (const table of ['projects', 'events', 'user']) await sql.query(`DELETE FROM ${table}`)
        await sql.query('INSERT INTO user (id, name, email, emailVerified, createdAt) VALUES ?',
          [people.map((id) => [id, id, id, 1, new Date()])])
        await sql.query('INSERT INTO instructors (user_id) VALUES ?',
          [instructors.map((id) => [id])])
        await sql.query('INSERT INTO administrators (user_id) VALUES ("root")')
        stores = mariaDbStores(sql, auth)
      } else {
        const memory = memoryStores()
        for (const id of people) memory.accounts.add(id)
        for (const id of instructors) memory.projects.instructors.add(id)
        memory.accounts.administrators.add('root')
        ;({ auth } = memoryAuth(memory.log))
        stores = memory
      }
    })

    afterEach(() => { vi.useRealTimers() })

    test('has how projects are shared, and nothing that changed nothing', async () => {
      await share()
      expect(await log()).toEqual(SHARED)
    })

    test('has what happens with labs', async () => {
      await runLab()
      expect(await log()).toEqual(LABS)
    })

    test('has what administrators do with accounts, and not the passwords', async () => {
      const id = await changeAccounts()
      expect(await log()).toEqual(accountsChanged(id))
    })

    test('has a project that goes as its owner joins a partner', async () => {
      const { link } = await ask<LabEntry>('hart', 'POST', '/labs', { name: 'Lab 3' })
      const { id } = await ask<{ id: string }>('ada', 'POST', '/labs/start', { link })
      await ask('ben', 'POST', '/labs/start', { link })
      await stores.shares.addLink(id, 'edit')
      const { links } = await stores.shares.sharingOf(id)
      const before = (await log()).length
      await ask('ben', 'POST', '/projects/join', { link: links.edit })
      expect((await log()).slice(before)).toEqual([
        ['ben', 'joined', 'ada', 'Lab 3', 'edit'],
        ['ben', 'project-deleted', null, 'Lab 3', null],
      ])
    })

    test('has what goes with an account, but not whose it was', async () => {
      const share = async (name: string, access: 'edit' | 'view', ...others: string[]) => {
        const id = await makeProject('hart', name)
        await stores.shares.addLink(id, access)
        const link = (await stores.shares.sharingOf(id)).links[access]
        for (const each of others) await ask(each, 'POST', '/projects/join', { link })
      }
      await share('Essay', 'edit', 'ben', 'ada')
      await share('Notes', 'view', 'ben')
      await makeProject('hart', 'Diary')
      await ask('hart', 'POST', '/labs', { name: 'Lab 3' })
      const before = (await log()).length
      await ask('root', 'DELETE', '/admin/accounts/hart')
      expect((await log()).slice(before)).toEqual([
        ['root', 'lab-deleted', null, 'Lab 3', null],
        ['root', 'project-passed-on', 'ben', 'Essay', null],
        ['root', 'project-deleted', null, 'Notes', null],
        ['root', 'account-deleted', null, 'hart', null],
      ])
    })

    test('has once what is asked for twice at the same moment', async () => {
      const twice = (...request: Parameters<typeof send>) =>
        Promise.all([send(...request), send(...request)])
      const id = await makeProject('ada', 'Essay')
      await stores.shares.addLink(id, 'edit')
      const { links } = await stores.shares.sharingOf(id)
      await twice('ben', 'POST', '/projects/join', { link: links.edit })
      await twice('root', 'DELETE', '/admin/accounts/sam')
      expect((await log()).slice(1)).toEqual([
        ['ben', 'joined', 'ada', 'Essay', 'edit'],
        ['root', 'account-deleted', null, 'sam', null],
      ])
    })

    test('never has a link', async () => {
      const id = await makeProject('ada', 'Essay')
      for (const access of ['edit', 'view'] as const) await stores.shares.addLink(id, access)
      const { links } = await stores.shares.sharingOf(id)
      await ask('ben', 'POST', '/projects/join', { link: links.edit })
      const lab = await ask<LabEntry>('hart', 'POST', '/labs', { name: 'Lab 3' })
      await ask('ben', 'POST', '/labs/start', { link: lab.link })
      const all = JSON.stringify(await list())
      expect(all).toContain('Lab 3')
      for (const link of [links.edit, links.view, lab.link]) expect(all).not.toContain(link)
    })

    test('says nothing any more of who somebody was whose account is deleted', async () => {
      const id = await changeAccounts()
      const project = await makeProject(id, 'Essay')
      await stores.shares.addLink(project, 'edit')
      const { edit } = (await stores.shares.sharingOf(project)).links
      await ask('ben', 'POST', '/projects/join', { link: edit })
      await ask('root', 'PATCH', '/admin/accounts/ben', { name: 'Ben Ito' })
      const before = (await log()).length
      await ask('root', 'DELETE', `/admin/accounts/${id}`)

      const { entries } = await list()
      expect(entries.map(said).reverse().slice(before - 4)).toEqual([
        ['root', 'signed-out', null, null, null],
        [null, 'link-made', null, 'Essay', 'edit'],
        ['ben', 'joined', null, 'Essay', 'edit'],
        ['root', 'account-renamed', 'ben', 'Ben Ito', 'ben'],
        ['root', 'project-passed-on', 'ben', 'Essay', null],
        ['root', 'account-deleted', null, 'cleo.marsh@example.edu', null],
      ])
      // Not the address from before either, nor in a column that the page does not show.
      const all = isMariaDb ? (await sql.query('SELECT * FROM events'))[0] : entries
      expect(JSON.stringify(all).match(/cleo/gi)).toHaveLength(1)
    })

    test('has names as they are, whatever is in them', async () => {
      const name = '<b>\'"; DROP TABLE events;\u202e👩🏽\u200d💻'
      const id = await makeProject('ada', name)
      await stores.shares.addLink(id, 'edit')
      expect(await log()).toEqual([['ada', 'link-made', null, name, 'edit']])
    })

    /** Has `actorId` do one thing at a certain time. */
    async function noteAt(at: string, kind: EventKind, actorId: string, subjectId?: string) {
      vi.useFakeTimers({ toFake: ['Date'], now: new Date(at) })
      await stores.log.note({ kind, actorId, subjectId })
    }

    test('is asked for by kind, by person and by time, and by all of those at once', async () => {
      await noteAt('2026-10-01T08:00:00.000Z', 'signed-in', 'ada')
      await noteAt('2026-10-02T08:00:00.000Z', 'joined', 'ben', 'ada')
      await noteAt('2026-10-03T08:00:00.000Z', 'left', 'ben', 'hart')
      await noteAt('2026-10-04T08:00:00.000Z', 'joined', 'ada', 'hart')
      const days = async (query: string) =>
        (await list(query)).entries.map(({ at }) => Number(at.slice(8, 10)))

      expect(await days('')).toEqual([4, 3, 2, 1])
      expect(await days('?kind=joined')).toEqual([4, 2])
      expect(await days('?kind=joined&kind=left')).toEqual([4, 3, 2])
      expect(await days('?kind=nothing')).toEqual([])
      expect(await days('?person=ada')).toEqual([4, 2, 1])
      expect(await days('?person=nobody')).toEqual([])
      expect(await days('?since=2026-10-03T08:00:00.000Z')).toEqual([4, 3])
      expect(await days('?kind=joined&person=ada&since=2026-10-02T09:00:00.000Z')).toEqual([4])
    })

    test('comes in parts, with nothing left out or twice, also within one moment', async () => {
      for (let i = 0; i < PART_LENGTH; i++) await noteAt('2026-10-01T08:00:00.000Z', 'left', 'ada')
      for (let i = 0; i < PART_LENGTH / 2; i++) {
        await noteAt('2026-10-02T08:00:00.000Z', 'left', 'ada')
      }
      const first = await list()
      expect([first.entries.length, first.hasMore]).toEqual([PART_LENGTH, true])
      // Meanwhile, which is not among the older ones.
      await noteAt('2026-10-03T08:00:00.000Z', 'left', 'ada')
      const olderThan = ({ at, id }: LogEntry) => list(`?before=${at}&beforeId=${id.toString()}`)
      const second = await olderThan(first.entries[PART_LENGTH - 1])
      expect([second.entries.length, second.hasMore]).toEqual([PART_LENGTH / 2, false])
      const ids = [...first.entries, ...second.entries].map((entry) => entry.id)
      expect(ids).toEqual([...new Set(ids)].sort((a, b) => b - a))
      expect(ids).toHaveLength(PART_LENGTH * 1.5)
      // Exactly as many as come at a time.
      const all = await olderThan(first.entries[PART_LENGTH / 2 - 1])
      expect([all.entries.length, all.hasMore]).toEqual([PART_LENGTH, false])
    })

    // The server without a database is only for trying things.
    describe.runIf(isMariaDb)('of whoever adds very many entries', () => {
      const AT = '2026-10-01T08:00:00.000Z'
      const later = (minutes: number) =>
        new Date(Date.parse(AT) + minutes * 60_000).toISOString()
      const fill = async (actorId: string | undefined, count = MANY_ENTRIES, minutes = 0) => {
        vi.useFakeTimers({ toFake: ['Date'], now: new Date(later(minutes)) })
        for (let i = 0; i < count; i++) {
          await stores.log.note({ kind: 'link-made', actorId, name: i.toString() })
        }
      }
      const count = async () => {
        const [rows] = await sql.query('SELECT 1 FROM events')
        return (rows as unknown[]).length
      }
      const newest = async () => {
        const { entries: [entry] } = await list()
        return [entry.at, ...said(entry)]
      }

      test('has all, up to a point', async () => {
        await fill('ada', MANY_ENTRIES - 1)
        await noteAt(later(1), 'link-made', 'ada')
        expect(await count()).toBe(MANY_ENTRIES)
      })

      test('has one more of each kind from then on, with the last of it', async () => {
        await fill('ada')
        await stores.log.note({ kind: 'link-made', actorId: 'ada', name: 'Essay', detail: 'edit' })
        await noteAt(later(10), 'member-removed', 'ada', 'hart')
        await noteAt(later(20), 'member-removed', 'ada', 'ben')
        expect(await newest()).toEqual([later(20), 'ada', 'member-removed', 'ben', null, null])
        expect(await count()).toBe(MANY_ENTRIES + 2)

        await noteAt(later(30), 'link-made', 'ada')
        expect(await newest()).toEqual([later(30), 'ada', 'link-made', null, null, null])
        expect(await count()).toBe(MANY_ENTRIES + 2)
        // Others have nothing to do with it.
        await noteAt(later(30), 'link-made', 'ben')
        await noteAt(later(30), 'link-made', 'ben')
        expect(await count()).toBe(MANY_ENTRIES + 4)
      })

      test('has all again once an hour has gone by', async () => {
        await fill('ada')
        await noteAt(later(5), 'left', 'ada', 'hart')
        // That one is not an hour old, but there are not many any more.
        await noteAt(later(61), 'left', 'ada', 'hart')
        expect(await count()).toBe(MANY_ENTRIES + 2)
        await fill('ada', MANY_ENTRIES, 66)
        expect(await count()).toBe(2 * MANY_ENTRIES + 2)
        // And now there are, but it is.
        await noteAt(later(67), 'left', 'ada', 'ben')
        expect(await newest()).toEqual([later(67), 'ada', 'left', 'ben', null, null])
        expect(await count()).toBe(2 * MANY_ENTRIES + 3)
      })

      test('never has what they did before replaced', async () => {
        await noteAt(AT, 'project-deleted', 'ada')
        await fill('ada', MANY_ENTRIES - 1)
        const before = await log()
        for (const minutes of [1, 2]) await noteAt(later(minutes), 'project-deleted', 'ada', 'ben')
        expect((await ask<LogPart>('root', 'GET', '/admin/log?kind=project-deleted')).entries
          .map(({ at }) => at)).toEqual([later(2), AT])
        expect(before).toHaveLength(MANY_ENTRIES)
      })

      test('stays that short, however many come at once', async () => {
        await fill('ada')
        await Promise.all(Array.from({ length: 200 }, (_, i) =>
          stores.log.note({ kind: i % 2 === 0 ? 'link-made' : 'link-ended', actorId: 'ada' })))
        expect(await count()).toBe(MANY_ENTRIES + 2)
      })

      test('stays that short if nobody can tell who it is, but only whom it is about', async () => {
        const wrong = (subjectId: string, detail: string) =>
          stores.log.note({ kind: 'sign-in-failed', actorId: null, subjectId, detail })
        // Also of administrators, whom anyone can try to be.
        for (const id of ['ada', 'root']) {
          for (let i = 0; i < MANY_ENTRIES; i++) await noteAt(AT, 'joined', 'root', id)
          for (let i = 0; i < MANY_ENTRIES + 5; i++) await wrong(id, i.toString())
        }
        await wrong('ben', '1')
        // Nor does it count what others did that is about them.
        const joined = 2 * MANY_ENTRIES
        expect(await count()).toBe(joined + 2 * (MANY_ENTRIES + 1) + 1)
        // Which does not count as something that they did.
        await stores.log.note({ kind: 'joined', actorId: 'ada' })
        await stores.log.note({ kind: 'joined', actorId: 'ada' })
        expect(await count()).toBe(joined + 2 * (MANY_ENTRIES + 1) + 3)
      })

      test('has all that administrators and scripts do', async () => {
        for (const actorId of ['root', undefined]) await fill(actorId, MANY_ENTRIES + 5)
        // Also if it is about someone who has many.
        await fill('ada')
        for (let i = 0; i < 2; i++) {
          await stores.log.note({ kind: 'signed-out', actorId: undefined, subjectId: 'ada' })
        }
        expect(await count()).toBe(2 * (MANY_ENTRIES + 5) + MANY_ENTRIES + 2)
      })
    })

    test.each([
      'since=yesterday', 'before=2026-10-01T08:00:00.000Z', 'beforeId=1', 'before=x&beforeId=1',
      'before=2026-10-01T08:00:00.000Z&beforeId=one',
    ])('refuses to look for %s', async (query) => {
      expect((await send('root', 'GET', `/admin/log?${query}`)).status).toBe(400)
    })

    describe('has what people change about their own account:', () => {
      let id: string
      let password: string
      let post: (path: string, body: object) => Promise<number>

      beforeEach(async () => {
        password = await stores.accounts.create(
          { name: 'Cleo', email: 'cleo@example.edu' }, 'root')
        // Those in memory have no way to sign in.
        if (!isMariaDb) await createAccount(auth, 'cleo@example.edu', 'Cleo', password)
        id = await accountOf(auth, 'cleo@example.edu')
        const { headers } = await auth.api.signInEmail(
          { body: { email: 'cleo@example.edu', password }, returnHeaders: true })
        const cookie = headers.getSetCookie().map((each) => each.split(';')[0]).join('; ')
        post = async (path, body) => (await auth.handler(
          new Request(`${ORIGIN}/api/auth/${path}`, {
            method: 'POST',
            headers: { 'content-type': 'application/json', origin: ORIGIN, cookie },
            body: JSON.stringify(body),
          }))).status
      })

      /** @returns the kinds, names and details since they signed in */
      const since = async () => {
        const all = (await list()).entries.reverse().map(({ kind, name, detail }) =>
          [kind, name, detail])
        return all.slice(all.findIndex(([kind]) => kind === 'signed-in') + 1)
      }

      test('that someone typed a wrong password for it, and nobody knows who', async () => {
        const wrong = { email: 'Cleo@example.edu', password: 'a guess' }
        expect(await post('sign-in/email', wrong)).toBe(401)
        await vi.waitFor(async () => {
          expect(await since()).toEqual([['sign-in-failed', null, '1']])
        })
        if (!isMariaDb) return
        const [{ kind, actor, subject }] = (await list()).entries
        expect([kind, actor, subject?.name]).toEqual(['sign-in-failed', null, 'Cleo'])
      })

      test('their name, with the one before', async () => {
        expect(await post('update-user', { name: ' Ada Lovelace ' })).toBe(200)
        expect(await post('update-user', { name: 'Ada Lovelace' })).toBe(200)
        expect(await post('update-user', { name: '' })).toBe(400)
        expect(await since()).toEqual([['own-name-changed', 'Ada Lovelace', 'Cleo']])
        if (!isMariaDb) return
        expect(said((await list()).entries[0]))
          .toEqual([id, 'own-name-changed', id, 'Ada Lovelace', 'Cleo'])
        await ask('root', 'DELETE', `/admin/accounts/${id}`)
        expect((await list()).entries.map(said)[1])
          .toEqual([null, 'own-name-changed', null, null, null])
      })

      test('their password', async () => {
        const change = (currentPassword: string) =>
          post('change-password', { currentPassword, newPassword: 'another password' })
        expect(await change('a guess')).toBe(400)
        expect(await change(password)).toBe(200)
        expect(await since()).toEqual([['own-password-changed', null, null]])
      })
    })
  })
})

describe.skipIf(DATABASE_URL === undefined)('the log of the server', () => {
  beforeAll(async () => {
    ({ url, sql, auth } = await databaseWithAccounts('log'))
    stores = mariaDbStores(sql, auth)
    await sql.query('INSERT INTO user (id, name, email, emailVerified, createdAt) VALUES ?',
      [['ada', 'ben', 'hart', 'sam', 'root'].map((id) => [id, id, id, 1, new Date()])])
    await sql.query('INSERT INTO instructors (user_id) VALUES ("hart"), ("sam"), ("root")')
    await sql.query('INSERT INTO administrators (user_id) VALUES ("root")')
  })
  afterAll(async () => { await sql.end() })

  test('has what the scripts do, as done on the server', async () => {
    const env = {
      ...process.env, DATABASE_URL: url, BETTER_AUTH_SECRET: SECRET, BETTER_AUTH_URL: ORIGIN,
    }
    const adminWith = (input: string, ...args: string[]) => execFileSync(
      process.execPath, ['--import', 'tsx', 'server/src/admin.ts', ...args],
      { env, encoding: 'utf-8', input, stdio: 'pipe' })
    const admin = (...args: string[]) => adminWith('', ...args)
    const email = 'cleo@example.edu'
    // Not as an argument, which others on the same machine could see (#1000).
    expect(() => admin('create', email, 'Cleo', 'a password')).toThrow('and at most --password')
    expect(() => admin('create', email, 'Cleo', '--password')).toThrow('There was no password.')
    expect(adminWith('a password\n', '--password', 'create', 'Cleo@Example.edu', ' Cleo '))
      .toBe('Whoever is cleo@example.edu signs in with the password that you typed.\n')
    const id = await accountOf(auth, email)
    expect(admin('rename', email, ' Cleo Marsh ')).toContain('is now shown as "Cleo Marsh".')
    expect(admin('chemail', email, 'cleo.marsh@example.edu')).toContain('from now on')
    admin('chemail', 'cleo.marsh@example.edu', email)
    expect(() => admin('chpwd', email, 'another one')).toThrow('and at most --password')
    expect(await hasPassword(auth, id, 'a password')).toBe(true)
    expect(adminWith('another one', '--password', 'chpwd', email)).not.toContain('another one')
    expect(await hasPassword(auth, id, 'another one')).toBe(true)
    expect(admin('chpwd', email)).toMatch(/password: \w{16}\n/)
    for (const role of ['instructor', 'administrator']) {
      admin(role, email, 'on')
      admin(role, email, 'off')
    }
    expect(await log()).toEqual([
      ['script', 'account-made', id, null, null],
      ['script', 'account-renamed', id, 'Cleo Marsh', 'Cleo'],
      ['script', 'changed-address', id, null, email],
      ['script', 'changed-address', id, null, 'cleo.marsh@example.edu'],
      ['script', 'password-reset', id, null, null],
      ['script', 'password-reset', id, null, null],
      ['script', 'instructor-made', id, null, null],
      ['script', 'instructor-ended', id, null, null],
      ['script', 'administrator-made', id, null, null],
      ['script', 'administrator-ended', id, null, null],
    ])
    admin('delete', email)
    expect((await log()).slice(-1)).toEqual([['script', 'account-deleted', null, email, null]])
  }, 30_000)

  test('does not stop what it cannot note', async () => {
    await sql.query('DELETE FROM events')
    await sql.query(`CREATE TRIGGER failing BEFORE INSERT ON events
                     FOR EACH ROW SIGNAL SQLSTATE '45000' SET MESSAGE_TEXT = 'no more events'`)
    const error = vi.spyOn(console, 'error').mockReturnValue()
    try {
      await share()
      await runLab()
      const id = await changeAccounts()
      await ask('root', 'DELETE', `/admin/accounts/${id}`)
      const password = await stores.accounts.create({ name: 'Dan', email: 'dan@example.edu' }, 'root')
      await auth.api.signInEmail({ body: { email: 'dan@example.edu', password } })
      expect(error).toHaveBeenCalledTimes(
        SHARED.length + LABS.length + accountsChanged(id).length + 3)
      expect(await log()).toEqual([])
    } finally {
      error.mockRestore()
      await sql.query('DROP TRIGGER failing')
    }
  })

  test('comes last, once the pages are told of an account that is gone', async () => {
    const calls: string[] = []
    const accessChanged = vi.spyOn(stores.documents, 'accessChanged')
      .mockImplementation(() => { calls.push('closed'); return Promise.resolve() })
    const note = vi.spyOn(stores.log, 'note')
      .mockImplementation(() => { calls.push('noted'); return Promise.resolve() })
    await stores.projects.create({ id: 'essay', ownerId: 'sam', name: 'Essay' })
    await stores.accounts.remove('sam', 'root')
    expect(calls).toEqual(['closed', 'noted'])
    accessChanged.mockRestore()
    note.mockRestore()
  })
})
