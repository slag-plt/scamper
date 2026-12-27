// @vitest-environment node

// Labs as those ask for them who run them, or start from one (#904), in memory and against a real MariaDB
// (which is skipped without one, see mariadb-stores.test.ts). What the tables themselves
// allow is labs.test.ts's business.

import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { giveUpProjects } from '../../server/src/accounts'
import { API_ROOT, route, type Stores } from '../../server/src/api'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import type { Instructor, LabDetail, LabEntry } from '../../src/fs/labs'
import type { Access, ProjectEntry } from '../../src/fs/projects'
import { DATABASE_URL, emptyDatabase } from './database'

/** The ids of everyone here, which are also their names and addresses. */
const INSTRUCTORS = ['hart', 'sam', 'kim']
const EVERYONE = [...INSTRUCTORS, 'ada', 'grace', 'cleo']

let sql: SqlPool

async function makeDatabase() {
  sql = await emptyDatabase('lab_routes', [])
  for (const id of EVERYONE) {
    await sql.query('INSERT INTO user (id, name, email) VALUES (?, ?, ?)', [id, id, id])
  }
}

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('labs %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    let stores: Stores
    let setInstructor: (userId: string, isOne: boolean) => Promise<unknown>

    beforeAll(async () => {
      if (isMariaDb) await makeDatabase()
    })

    afterEach(() => { vi.restoreAllMocks() })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    beforeEach(async () => {
      if (isMariaDb) {
        for (const table of ['labs', 'projects', 'instructors']) await sql.query(`DELETE FROM ${table}`)
        stores = mariaDbStores(sql)
        setInstructor = (userId, isOne) => sql.query(
          isOne
            ? 'INSERT INTO instructors (user_id) VALUES (?)'
            : 'DELETE FROM instructors WHERE user_id = ?',
          [userId])
      } else {
        const memory = memoryStores()
        const { instructors } = memory.projects
        stores = memory
        setInstructor = (userId, isOne) =>
          Promise.resolve(isOne ? instructors.add(userId) : instructors.delete(userId))
      }
      for (const userId of INSTRUCTORS) await setInstructor(userId, true)
    })

    /** Asks for `path` as Hart. */
    const send = (method: string, path: string, body?: unknown, userId = 'hart') =>
      route({ method, path: API_ROOT + path, body, client: 'test', now: new Date(), userId }, stores)

    /** @returns the status that `send` gets */
    const statusOf = async (...request: Parameters<typeof send>) => (await send(...request)).status

    const listOf = async (userId = 'hart') =>
      (await send('GET', '/labs', undefined, userId)).body as { isInstructor: boolean; labs: LabEntry[] }

    async function make(name = 'Lab 3', starter?: unknown): Promise<LabEntry> {
      const { status, body } = await send('POST', '/labs', { name, starter })
      expect(status).toBe(200)
      return body as LabEntry
    }

    async function makeProject(name: string, userId = 'hart'): Promise<string> {
      return ((await send('POST', '/projects', { name }, userId)).body as { id: string }).id
    }

    const describeLab = async (id: string, userId = 'hart') => {
      const { now, ...lab } = (await send('GET', `/labs/${id}`, undefined, userId)).body as LabDetail
      expect(Math.abs(Date.parse(now) - Date.now())).toBeLessThan(5000)
      return lab
    }

    /** Changes a lab, which has to work. @returns how it is then */
    async function change(method: string, path: string, body?: unknown): Promise<LabEntry> {
      const reply = await send(method, `/labs/${path}`, body)
      expect(reply.status).toBe(200)
      return reply.body as LabEntry
    }

    const addStaff = (id: string, email: string) => send('PUT', `/labs/${id}/staff`, { email })

    // ---------- making one ----------

    test('an instructor makes one, with a link', async () => {
      const lab = await make(' Lab 3 ')
      expect(lab).toEqual({
        id: expect.stringMatching(/^[\da-f-]{36}$/) as string,
        name: 'Lab 3',
        owner: 'hart',
        isOwner: true,
        starter: null,
        link: expect.stringMatching(/^[\w-]{22}$/) as string,
        groups: 0,
        editedAt: null,
      })
      expect(await listOf()).toEqual({ isInstructor: true, labs: [lab] })
      expect(await describeLab(lab.id)).toEqual({ lab, staff: [], groups: [] })
    })

    test('nobody else does', async () => {
      expect(await statusOf('POST', '/labs', { name: 'Lab 3' }, 'ada')).toBe(403)
      expect(await listOf('ada')).toEqual({ isInstructor: false, labs: [] })
      // Nor someone who is no instructor any more since the route has asked.
      expect(await stores.labs.create('ada', 'Lab 3', null)).toBeUndefined()
      await setInstructor('ada', true)
      expect(await listOf('ada')).toEqual({ isInstructor: true, labs: [] })
    })

    test('the newest is listed first, and only for those who run it', async () => {
      const made: string[] = []
      for (const name of ['Lab 1', 'Lab 2', 'Lab 3']) {
        made.unshift((await make(name)).id)
        await new Promise((resolve) => setTimeout(resolve, 5))
      }
      expect((await listOf()).labs.map(({ id }) => id)).toEqual(made)
      expect(await listOf('kim')).toEqual({ isInstructor: true, labs: [] })
    })

    test.each([undefined, '', '  ', 'x'.repeat(256), 7])('none is called %j', async (name) => {
      const { id } = await make()
      expect(await statusOf('POST', '/labs', { name })).toBe(400)
      expect(await statusOf('PATCH', `/labs/${id}`, { name })).toBe(400)
      if (name !== undefined) {
        expect(await statusOf('PATCH', `/labs/${id}`, { name, starter: null })).toBe(400)
      }
      expect((await listOf()).labs.map((lab) => lab.name)).toEqual(['Lab 3'])
    })

    // ---------- what students start with ----------

    test('it starts with a project of its owner\'s, whatever becomes of that', async () => {
      const starter = await makeProject('Starter')
      const { id, starter: atFirst } = await make('Lab 3', starter)
      expect(atFirst).toEqual({ id: starter, name: 'Starter' })
      await send('PATCH', `/projects/${starter}`, { name: 'Files' })
      expect((await describeLab(id)).lab.starter).toEqual({ id: starter, name: 'Files' })
      await send('DELETE', `/projects/${starter}`)
      expect((await describeLab(id)).lab.starter).toBe('gone')
      expect((await change('PATCH', id, { starter: null })).starter).toBeNull()
    })

    test('with no other project', async () => {
      const { id } = await make('Lab 3', null)
      const theirs = await makeProject('Theirs', 'ada')
      await stores.shares.addLink(theirs, 'edit')
      const link = (await stores.shares.sharingOf(theirs)).links.edit ?? ''
      expect(await stores.shares.follow('hart', link)).toEqual({ id: theirs })
      for (const starter of [theirs, await stores.projects.scratchOf('hart'), 'none', '']) {
        expect(await statusOf('POST', '/labs', { name: 'Lab 4', starter })).toBe(409)
        expect(await statusOf('PATCH', `/labs/${id}`, { name: 'Lab 4', starter })).toBe(409)
      }
      expect(await statusOf('POST', '/labs', { name: 'Lab 4', starter: 7 })).toBe(400)
      expect(await statusOf('PATCH', `/labs/${id}`, { starter: 7 })).toBe(400)
      expect((await listOf()).labs).toEqual([(await describeLab(id)).lab])
      expect((await describeLab(id)).lab).toMatchObject({ name: 'Lab 3', starter: null })
    })

    // ---------- changing it ----------

    test('its name and starter change together or alone', async () => {
      const { id } = await make()
      const starter = { id: await makeProject('Starter'), name: 'Starter' }
      expect(await change('PATCH', id, { name: 'Lab 4', starter: starter.id }))
        .toMatchObject({ name: 'Lab 4', starter })
      expect(await change('PATCH', id, { name: 'Lab 5' })).toMatchObject({ name: 'Lab 5', starter })
      expect(await change('PATCH', id, { starter: null }))
        .toMatchObject({ name: 'Lab 5', starter: null })
    })

    test('its link is made anew, and ends', async () => {
      const { id, link } = await make()
      const { link: second } = await change('PUT', `${id}/link`)
      expect(second).toMatch(/^[\w-]{22}$/)
      expect(second).not.toBe(link)
      expect((await change('DELETE', `${id}/link`)).link).toBeNull()
      expect((await change('PUT', `${id}/link`)).link).toMatch(/^[\w-]{22}$/)
    })

    test('it is deleted, and nothing else is', async () => {
      const starter = await makeProject('Starter')
      const [kept, { id }] = [await make('Kept', starter), await make('Lab 3', starter)]
      await addStaff(id, 'sam')
      expect(await statusOf('DELETE', `/labs/${id}`)).toBe(204)
      expect(await statusOf('GET', `/labs/${id}`)).toBe(404)
      expect([(await listOf()).labs, (await listOf('sam')).labs]).toEqual([[kept], []])
    })

    // ---------- who runs it ----------

    test('its owner adds other instructors by their address', async () => {
      const { id } = await make()
      expect((await addStaff(id, ' Sam ')).body).toEqual({ staff: [{ id: 'sam', name: 'sam' }] })
      await new Promise((resolve) => setTimeout(resolve, 5))
      await addStaff(id, 'kim')
      const both: Instructor[] = [{ id: 'sam', name: 'sam' }, { id: 'kim', name: 'kim' }]
      // Again, which changes nothing.
      expect((await addStaff(id, 'sam')).body).toEqual({ staff: both })
      for (const email of ['ada', 'hart', 'nobody', 'sám', '']) {
        expect(await statusOf('PUT', `/labs/${id}/staff`, { email })).toBe(404)
      }
      expect(await statusOf('PUT', `/labs/${id}/staff`, {})).toBe(400)
      expect((await describeLab(id)).staff).toEqual(both)
    })

    test('they see it as its owner does, and leave it as it is', async () => {
      const { id } = await make('Lab 3', await makeProject('Starter'))
      await addStaff(id, 'sam')
      await addStaff(id, 'kim')
      const asOwner = await describeLab(id)
      expect(await describeLab(id, 'sam'))
        .toEqual({ ...asOwner, lab: { ...asOwner.lab, isOwner: false } })
      expect((await listOf('sam')).labs).toEqual([{ ...asOwner.lab, isOwner: false }])
      for (const [method, path, body] of [
        ['PATCH', '', { name: 'Mine' }], ['DELETE', ''], ['PUT', '/link'], ['DELETE', '/link'],
        ['PUT', '/staff', { email: 'kim' }], ['DELETE', '/staff/kim'],
      ] as const) {
        expect(await statusOf(method, `/labs/${id}${path}`, body, 'sam')).toBe(403)
      }
      expect(await describeLab(id)).toEqual(asOwner)
    })

    test('until they leave, or are removed', async () => {
      const { id } = await make()
      await addStaff(id, 'sam')
      await addStaff(id, 'kim')
      expect(await statusOf('DELETE', `/labs/${id}/staff/sam`, undefined, 'sam')).toBe(204)
      expect(await statusOf('DELETE', `/labs/${id}/staff/kim`)).toBe(204)
      expect((await describeLab(id)).staff).toEqual([])
      for (const userId of ['sam', 'kim']) {
        expect(await statusOf('GET', `/labs/${id}`, undefined, userId)).toBe(404)
      }
    })

    test('for anyone else it is not there', async () => {
      const lab = await make()
      for (const userId of ['kim', 'ada']) {
        for (const [method, path] of [
          ['GET', ''], ['PATCH', ''], ['DELETE', ''], ['PUT', '/link'], ['DELETE', '/link'],
          ['PUT', '/staff'], ['DELETE', `/staff/${userId}`],
        ]) {
          const body = { name: 'Mine', email: userId }
          expect(await statusOf(method, `/labs/${lab.id}${path}`, body, userId)).toBe(404)
        }
      }
      expect(await describeLab(lab.id)).toEqual({ lab, staff: [], groups: [] })
    })

    test('nor for those who are no instructors any more', async () => {
      const { id } = await make()
      await addStaff(id, 'sam')
      const before = await describeLab(id)
      await setInstructor('hart', false)
      expect(await listOf()).toEqual({ isInstructor: false, labs: [] })
      expect(await statusOf('PATCH', `/labs/${id}`, { name: 'Lab 4' })).toBe(404)
      expect((await describeLab(id, 'sam')).lab.name).toBe('Lab 3')
      await setInstructor('sam', false)
      expect(await statusOf('GET', `/labs/${id}`, undefined, 'sam')).toBe(404)
      await setInstructor('hart', true)
      // With Sam still in it, whom Hart can remove.
      expect(await describeLab(id)).toEqual(before)
    })

    test('a change of one leaves the others alone', async () => {
      const starter = await makeProject('Starter')
      const [mine, other] = [await make('Mine', starter), await make('Other', starter)]
      await addStaff(mine.id, 'sam')
      await addStaff(other.id, 'kim')
      const theirs = (await send('POST', '/labs', { name: 'Theirs' }, 'kim')).body as LabEntry
      const others = () => Promise.all([describeLab(other.id), describeLab(theirs.id, 'kim')])
      const before = await others()
      expect((await listOf('sam')).labs.map(({ id }) => id)).toEqual([mine.id])

      await change('PATCH', mine.id, { name: 'Changed', starter: null })
      await change('PUT', `${mine.id}/link`)
      await change('DELETE', `${mine.id}/link`)
      await addStaff(mine.id, 'kim')
      await send('DELETE', `/labs/${mine.id}/staff/kim`)
      expect(await others()).toEqual(before)
      await send('DELETE', `/labs/${mine.id}`)
      expect(await others()).toEqual(before)
    })

    test('a change says so if the lab is deleted meanwhile', async () => {
      const { id } = await make()
      vi.spyOn(stores.labs, 'rename').mockImplementationOnce(() => stores.labs.remove(id))
      expect(await statusOf('PATCH', `/labs/${id}`, { name: 'Lab 4' })).toBe(404)
    })

    test('the rest is refused', async () => {
      const { id } = await make()
      for (const [method, path, status] of [
        ['PUT', '/labs', 405], ['POST', `/labs/${id}`, 405], ['GET', `/labs/${id}/link`, 405],
        ['GET', `/labs/${id}/staff`, 405], ['PUT', `/labs/${id}/staff/sam`, 405],
        ['GET', '/labs/none', 404], ['GET', `/labs/${id}/groups`, 404],
        ['DELETE', `/labs/${id}/link/more`, 404], ['DELETE', `/labs/${id}/staff/sam/more`, 404],
        ['GET', '/labsite', 404], ['GET', '/labs/%', 400], ['DELETE', '/projects/%', 400],
      ] as const) {
        expect([path, await statusOf(method, path)]).toEqual([path, status])
      }
    })

    // ---------- starting one ----------

    const follow = (link: string | null, userId = 'ada') =>
      send('POST', '/labs/link', { link }, userId)

    /** @returns the id of the project that `userId` has started then */
    async function start(link: string | null, userId = 'ada'): Promise<string> {
      const { status, body } = await send('POST', '/labs/start', { link }, userId)
      expect(status).toBe(200)
      return (body as { id: string }).id
    }

    const projectsOf = async (userId = 'ada') =>
      ((await send('GET', '/projects', undefined, userId)).body as { projects: ProjectEntry[] })
        .projects.filter(({ isScratch }) => !isScratch)

    const save = (project: string, name: string, text: string, userId = 'hart') =>
      send('PUT', `/projects/${project}/fs/files/${encodeURIComponent(name)}`,
        new TextEncoder().encode(text), userId)

    /** @returns what the files of a project hold, by name */
    async function filesIn(project: string, userId = 'ada'): Promise<Record<string, string>> {
      const { body } = await send('GET', `/projects/${project}/fs/files`, undefined, userId)
      const { files } = body as { files: { name: string }[] }
      return Object.fromEntries(await Promise.all(files.map(async ({ name }) => {
        const path = `/projects/${project}/fs/files/${encodeURIComponent(name)}`
        return [name, new TextDecoder().decode((await send('GET', path, undefined, userId)).bytes)] as const
      })))
    }

    /** Has `userId` follow a link to a project. */
    async function join(project: string, access: Access, userId = 'grace') {
      await stores.shares.addLink(project, access)
      const link = (await stores.shares.sharingOf(project)).links[access] ?? ''
      expect(await stores.shares.follow(userId, link)).toMatchObject({ id: project })
    }

    test('its link gives a student a project with the starter\'s files', async () => {
      const starter = await makeProject('Starter')
      for (const name of ['lab.scm', 'data/a.csv', 'empty/.folder']) await save(starter, name, `; ${name}`)
      const { id, link } = await make('Lab 3', starter)
      await addStaff(id, 'sam')
      expect((await follow(link)).body).toEqual({ name: 'Lab 3', instructors: ['hart', 'sam'] })

      const project = await start(link)
      expect(await projectsOf()).toEqual([expect.objectContaining({
        id: project, name: 'Lab 3', owner: 'ada', role: 'owner', others: [],
        lab: { id, name: 'Lab 3', instructors: ['hart', 'sam'], hasLink: true },
      })])
      expect(await filesIn(project)).toEqual({
        'lab.scm': '; lab.scm', 'data/a.csv': '; data/a.csv', 'empty/.folder': '; empty/.folder',
      })
      expect((await describeLab(id)).lab.groups).toBe(1)
      // Which is a copy.
      await save(project, 'lab.scm', '; mine', 'ada')
      expect((await filesIn(starter, 'hart'))['lab.scm']).toBe('; lab.scm')
    })

    test('as they are by then, or none', async () => {
      const starter = await makeProject('Starter')
      await save(starter, 'lab.scm', '; one')
      const { id, link } = await make('Lab 3', starter)
      const first = await start(link)
      await save(starter, 'lab.scm', '; two')
      expect(await filesIn(await start(link, 'grace'), 'grace')).toEqual({ 'lab.scm': '; two' })
      await send('DELETE', `/projects/${starter}`)
      expect((await describeLab(id)).lab.starter).toBe('gone')
      expect(await filesIn(await start(link, 'kim'), 'kim')).toEqual({})
      expect(await filesIn(first)).toEqual({ 'lab.scm': '; one' })
    })

    test('and only one, however often they start', async () => {
      const starter = await makeProject('Starter')
      for (const name of ['a.scm', 'b.scm', 'c.scm']) await save(starter, name, name)
      const { link } = await make('Lab 3', starter)
      const startAtOnce = async (of: string | null, userId?: string) =>
        [...new Set(await Promise.all([1, 2, 3, 4].map(() => start(of, userId))))]
      const started = await startAtOnce(link)
      expect(started).toHaveLength(1)
      // Without files to copy, they do not wait for each other before the database.
      for (let round = 0; round < 10; round++) {
        const { link: empty } = await make('Lab 4')
        expect(await startAtOnce(empty, 'grace')).toHaveLength(1)
      }
      await send('PATCH', `/projects/${started[0]}`, { name: 'Mine' }, 'ada')
      expect(await start(link)).toBe(started[0])
      expect((await projectsOf()).map(({ id }) => id)).toEqual([started[0]])
      expect((await follow(link)).body).toMatchObject({ started: { id: started[0], name: 'Mine' } })
    })

    test('until they delete it', async () => {
      const { id, link } = await make()
      const project = await start(link)
      await send('DELETE', `/projects/${project}`, undefined, 'ada')
      expect((await describeLab(id)).lab.groups).toBe(0)
      expect((await follow(link)).body).not.toHaveProperty('started.id')
      expect(await start(link)).not.toBe(project)
    })

    test('a file that is renamed while they start is no obstacle', async () => {
      const starter = await makeProject('Starter')
      await save(starter, 'old.scm', '; one')
      const { link } = await make('Lab 3', starter)
      const list = stores.files.list.bind(stores.files)
      vi.spyOn(stores.files, 'list').mockImplementationOnce(async (from) => {
        const files = await list(from)
        await send('POST', `/projects/${starter}/fs/rename`, { from: 'old.scm', to: 'new.scm' })
        return files
      })
      expect(await filesIn(await start(link))).toEqual({ 'new.scm': '; one' })
      expect(await projectsOf()).toHaveLength(1)
    })

    test('but it is an error if nothing helps', async () => {
      const { link } = await make('Lab 3', await makeProject('Starter'))
      const create = vi.spyOn(stores.documents, 'createProject')
      create.mockResolvedValue({ missing: 'a.scm' })
      await expect(stores.labs.start('ada', link ?? '')).rejects.toThrow('keep changing')
      create.mockRejectedValue(new Error('away'))
      await expect(stores.labs.start('ada', link ?? '')).rejects.toThrow('away')
      expect(create).toHaveBeenCalledTimes(6)
      create.mockRestore()
      // The last try can have worked all the same, with only its answer lost.
      const reallyCreate = stores.documents.createProject.bind(stores.documents)
      vi.spyOn(stores.documents, 'createProject').mockImplementation(async (...asked) => {
        await reallyCreate(...asked)
        throw new Error('lost')
      })
      expect(await start(link)).toBe((await projectsOf())[0].id)
    })

    test('nor does a lab that is deleted meanwhile leave them with half a project', async () => {
      const { id, link } = await make('Lab 3', await makeProject('Starter'))
      const list = stores.files.list.bind(stores.files)
      vi.spyOn(stores.files, 'list').mockImplementationOnce(async (from) => {
        await send('DELETE', `/labs/${id}`)
        return list(from)
      })
      expect(await statusOf('POST', '/labs/start', { link }, 'ada')).toBe(404)
      expect(await projectsOf()).toEqual([])
    })

    test('it tells of a partner\'s project, which one may edit', async () => {
      const { link } = await make()
      const project = await start(link)
      await join(project, 'view')
      expect((await follow(link, 'grace')).body).toEqual({ name: 'Lab 3', instructors: ['hart'] })
      await join(project, 'edit')
      const joined = { id: project, name: 'Lab 3' }
      expect((await follow(link, 'grace')).body).toMatchObject({ joined })
      const own = await start(link, 'grace')
      expect((await follow(link, 'grace')).body)
        .toMatchObject({ joined, started: { id: own, name: 'Lab 3' } })
      expect((await follow(link)).body).not.toHaveProperty('joined.id')
    })

    test('of the one that they joined last, if there are several', async () => {
      const { link } = await make()
      // In memory it is the one made last.
      const [first, second] = [await start(link), await start(link, 'kim')]
      await join(first, 'edit')
      await new Promise((resolve) => setTimeout(resolve, 5))
      await join(second, 'edit')
      expect((await follow(link, 'grace')).body).toMatchObject({ joined: { id: second } })
    })

    test.runIf(isMariaDb)('also of one that a partner has left them, who can start still', async () => {
      await sql.query('INSERT INTO user (id, name, email) VALUES (\'zoe\', \'zoe\', \'zoe\')')
      const { id, link } = await make()
      const project = await start(link, 'zoe')
      await join(project, 'edit')
      await giveUpProjects(sql, 'zoe')
      await sql.query('DELETE FROM user WHERE id = \'zoe\'')
      expect((await follow(link, 'grace')).body)
        .toMatchObject({ joined: { id: project }, started: undefined })
      expect(await start(link, 'grace')).not.toBe(project)
      expect((await describeLab(id)).lab.groups).toBe(2)
    })

    test('and leads nowhere once it has ended', async () => {
      const { id, link } = await make()
      const project = await start(link)
      const { link: second } = await change('PUT', `${id}/link`)
      for (const wrong of [link, second?.toUpperCase(), `${second} `, '']) {
        expect(await statusOf('POST', '/labs/link', { link: wrong }, 'ada')).toBe(404)
        expect(await statusOf('POST', '/labs/start', { link: wrong }, 'ada')).toBe(404)
      }
      expect(await start(second)).toBe(project)
      await change('DELETE', `${id}/link`)
      expect(await statusOf('POST', '/labs/start', { link: second }, 'ada')).toBe(404)
      expect(await statusOf('POST', '/labs/start', {}, 'ada')).toBe(400)
      expect(await statusOf('GET', '/labs/link')).toBe(405)
    })

    // ---------- a project in a lab ----------

    const labOf = async (project: string, userId = 'ada') =>
      (await projectsOf(userId)).find(({ id }) => id === project)?.lab

    test('everyone who has one is told who can see it', async () => {
      const { id, link } = await make()
      const project = await start(link)
      await join(project, 'view')
      const lab = { id, name: 'Lab 4', instructors: ['hart'], hasLink: true }
      await send('PATCH', `/labs/${id}`, { name: 'Lab 4' })
      expect([await labOf(project), await labOf(project, 'grace')]).toEqual([lab, lab])
      await addStaff(id, 'sam')
      await addStaff(id, 'kim')
      expect((await labOf(project))?.instructors).toEqual(['hart', 'sam', 'kim'])
      await setInstructor('hart', false)
      await send('DELETE', `/labs/${id}/staff/kim`, undefined, 'kim')
      expect((await labOf(project))?.instructors).toEqual(['sam'])
      expect(await labOf(await makeProject('Other', 'ada'))).toBeUndefined()
    })

    test('its owner takes it out, once nobody can start any more', async () => {
      const { id, link } = await make()
      const project = await start(link)
      await join(project, 'edit')
      const takeOut = (userId: string) =>
        statusOf('DELETE', `/projects/${project}/lab`, undefined, userId)
      expect(await takeOut('ada')).toBe(409)
      expect((await labOf(project))?.hasLink).toBe(true)
      await change('DELETE', `${id}/link`)
      expect((await labOf(project))?.hasLink).toBe(false)
      expect([await takeOut('grace'), await takeOut('hart'), await takeOut('kim')])
        .toEqual([403, 403, 404])
      expect((await describeLab(id)).lab.groups).toBe(1)
      // Again, as after an answer that was lost.
      expect([await takeOut('ada'), await takeOut('ada')]).toEqual([204, 204])
      expect(await statusOf('GET', `/projects/${project}/lab`, undefined, 'ada')).toBe(405)
      expect((await describeLab(id)).lab.groups).toBe(0)
      expect([await labOf(project), await labOf(project, 'grace')]).toEqual([undefined, undefined])
      expect(await start((await change('PUT', `${id}/link`)).link)).not.toBe(project)
    })

    test('a student is in several labs, each with a project of its own', async () => {
      const mine = await make('Mine')
      const theirs = (await send('POST', '/labs', { name: 'Theirs' }, 'kim')).body as LabEntry
      await addStaff(mine.id, 'sam')
      const [first, second] = [await start(mine.link), await start(theirs.link)]
      expect(second).not.toBe(first)
      const partners = await start(mine.link, 'grace')
      const kims = { id: theirs.id, name: 'Theirs', instructors: ['kim'], hasLink: true }
      expect(await labOf(first)).toEqual({
        id: mine.id, name: 'Mine', instructors: ['hart', 'sam'], hasLink: true,
      })
      expect(await labOf(second)).toEqual(kims)
      for (const [link, id] of [[mine.link, first], [theirs.link, second]] as const) {
        expect((await follow(link)).body).toMatchObject({ started: { id }, joined: undefined })
      }

      await change('DELETE', `${mine.id}/link`)
      expect(await statusOf('DELETE', `/projects/${second}/lab`, undefined, 'ada')).toBe(409)
      expect(await statusOf('DELETE', `/projects/${first}/lab`, undefined, 'ada')).toBe(204)
      expect([await labOf(first), await labOf(second)]).toEqual([undefined, kims])
      expect((await labOf(partners, 'grace'))?.name).toBe('Mine')
    })

    test('it stays when its lab is deleted, and is like any other', async () => {
      const { id, link } = await make()
      const project = await start(link)
      await send('DELETE', `/labs/${id}`)
      expect(await projectsOf()).toEqual([expect.objectContaining({ id: project, lab: undefined })])
      expect(await statusOf('DELETE', `/projects/${project}/lab`, undefined, 'ada')).toBe(204)
    })

    // ---------- its instructors in a student's project ----------

    /** Has Ada start one from a lab with Sam, share it, and make a file. */
    async function startShared() {
      const { id, link } = await make()
      await addStaff(id, 'sam')
      const project = await start(link)
      await join(project, 'edit', 'grace')
      await join(project, 'view', 'cleo')
      await save(project, 'a.scm', '; one', 'ada')
      return { id, link, project }
    }

    /** @returns what someone is in a project, and what their list says of it */
    const roleIn = async (project: string, userId: string) => [
      ((await send('GET', `/projects/${project}`, undefined, userId)).body as ProjectEntry).role,
      (await projectsOf(userId)).find(({ id }) => id === project)?.role,
    ]

    test('each person has the one role in it that gives them the most', async () => {
      const { link, project } = await startShared()
      expect(await roleIn(project, 'ada')).toEqual(['owner', 'owner'])
      expect(await roleIn(project, 'grace')).toEqual(['edit', 'edit'])
      expect(await roleIn(project, 'cleo')).toEqual(['view', 'view'])
      // Which is not in their list.
      expect(await roleIn(project, 'hart')).toEqual(['instructor', undefined])
      expect(await roleIn(project, 'sam')).toEqual(['instructor', undefined])
      expect(await statusOf('GET', `/projects/${project}`, undefined, 'kim')).toBe(404)

      await join(project, 'view', 'sam')
      expect(await roleIn(project, 'sam')).toEqual(['instructor', 'instructor'])
      await join(project, 'edit', 'sam')
      expect(await roleIn(project, 'sam')).toEqual(['edit', 'edit'])
      expect(await roleIn(await start(link, 'hart'), 'hart')).toEqual(['owner', 'owner'])
      const other = await makeProject('Other', 'ada')
      expect(await statusOf('GET', `/projects/${other}`)).toBe(404)
      // Nor does the storage find it for them, whoever asks that.
      expect(await stores.projects.find('hart', other)).toBeUndefined()
      expect(await stores.projects.find('kim', project)).toBeUndefined()
    })

    test('the pages of its projects are told of a change, and no others', async () => {
      const { id, link, project } = await startShared()
      const theirs = await start(link, 'grace')
      await start((await make('Lab 4')).link)
      const told: string[] = []
      vi.spyOn(stores.documents, 'accessChanged').mockImplementation(async (changed) => {
        await new Promise((resolve) => setTimeout(resolve, 10))
        told.push(changed)
      })
      await change('PATCH', id, { name: 'Lab 5' })
      // By the time that this is answered.
      expect(told.sort()).toEqual([project, theirs].sort())
    })

    test('whoever asks for one gets what their list says of it', async () => {
      const { project } = await startShared()
      for (const userId of ['ada', 'grace', 'cleo']) {
        const [listed] = await projectsOf(userId)
        expect((await send('GET', `/projects/${project}`, undefined, userId)).body).toEqual(listed)
      }
      expect((await send('GET', `/projects/${project}`)).body).toEqual({
        ...(await projectsOf())[0], role: 'instructor', others: ['ada', 'grace', 'cleo'],
      })
    })

    test('an instructor may do with its files what those may who edit it', async () => {
      const { project } = await startShared()
      const at = `/projects/${project}`
      expect(await filesIn(project, 'hart')).toEqual({ 'a.scm': '; one' })
      expect((await save(project, 'a.scm', '; two')).status).toBe(204)
      expect((await save(project, 'b.scm', '; b', 'sam')).status).toBe(204)
      for (const request of [
        ['POST', `${at}/history/files/a.scm`, { contents: '; two', force: true }],
        ['GET', `${at}/history/files`], ['GET', `${at}/history/files/a.scm`],
        ['POST', `${at}/documents`, { name: 'a.scm' }],
      ] as [string, string, unknown?][]) {
        expect([request[1], await statusOf(...request)]).toEqual([request[1], 200])
      }
      const index = (await send('GET', `${at}/history/files/a.scm`, undefined, 'ada')).body
      expect(JSON.stringify(index)).toContain('"hart"')
      expect(await statusOf('POST', `${at}/fs/rename`, { from: 'b.scm', to: 'c.scm' })).toBe(204)
      expect(await statusOf('DELETE', `${at}/fs/files/c.scm`)).toBe(204)
      expect(await filesIn(project)).toEqual({ 'a.scm': '; two' })

      const from = { project, folder: '', names: ['a.scm'] }
      expect(await statusOf('POST', '/projects', { name: 'A copy', from })).toBe(200)
      const back = { project: (await projectsOf('hart'))[0].id, folder: '', names: [] }
      expect(await statusOf('POST', `${at}/files`, { from: back })).toBe(204)
    })

    test('and nothing else with the project', async () => {
      const { project } = await startShared()
      const at = `/projects/${project}`
      for (const [method, path, body] of [
        ['PATCH', at, { name: 'Mine' }], ['DELETE', at], ['DELETE', `${at}/lab`],
        ['GET', `${at}/sharing`], ['DELETE', `${at}/sharing`],
        ['PUT', `${at}/sharing/links/edit`], ['DELETE', `${at}/sharing/members/grace`],
        ['PUT', `${at}/archived`], ['DELETE', `${at}/membership`],
      ] as [string, string, unknown?][]) {
        expect([method, path, await statusOf(method, path, body)]).toEqual([method, path, 403])
      }
      // Unless they have it by a link too.
      await join(project, 'view', 'sam')
      expect(await statusOf('PUT', `${at}/archived`, undefined, 'sam')).toBe(204)
      expect((await projectsOf('sam'))[0].isArchived).toBe(true)
      expect(await statusOf('DELETE', `${at}/membership`, undefined, 'sam')).toBe(204)
      expect(await roleIn(project, 'sam')).toEqual(['instructor', undefined])
    })

    test('until they do not run the lab any more, or it is in none', async () => {
      const { id, project } = await startShared()
      const { project: other } = await startShared()
      const seenBy = async (userId: string) => {
        const [found, files] = await Promise.all([
          statusOf('GET', `/projects/${project}`, undefined, userId),
          statusOf('GET', `/projects/${project}/fs/files`, undefined, userId),
        ])
        expect(files).toBe(found)
        return found === 200
      }
      expect([await seenBy('hart'), await seenBy('sam')]).toEqual([true, true])
      await setInstructor('hart', false)
      expect([await seenBy('hart'), await seenBy('sam')]).toEqual([false, true])
      await setInstructor('hart', true)
      await send('DELETE', `/labs/${id}/staff/sam`)
      expect([await seenBy('hart'), await seenBy('sam')]).toEqual([true, false])
      await addStaff(id, 'sam')
      await change('DELETE', `${id}/link`)
      await send('DELETE', `/projects/${project}/lab`, undefined, 'ada')
      expect([await seenBy('hart'), await seenBy('sam')]).toEqual([false, false])

      expect((await send('GET', `/projects/${other}`)).status).toBe(200)
      for (const lab of (await listOf()).labs) await send('DELETE', `/labs/${lab.id}`)
      expect(await statusOf('GET', `/projects/${other}`)).toBe(404)
      expect(await seenBy('ada')).toBe(true)
    })

    test.runIf(isMariaDb)('nothing in it is newer than itself when it is started', async () => {
      const starter = await makeProject('Starter')
      for (const name of ['a.scm', 'b.scm']) await save(starter, name, name)
      const project = await start((await make('Lab 3', starter)).link)
      const [rows] = await sql.query<RowDataPacket[]>(
        `SELECT COUNT(*) AS n FROM files JOIN lab_projects USING (project_id)
          WHERE project_id = ? AND updated_at = started_at`, [project])
      expect(rows[0].n).toBe(2)
    })

    test.runIf(isMariaDb)('a lab says when a student last edited', async () => {
      const [{ id, link }, other] = [await make(), await make('Other')]
      const [ada] = [await start(link), await start(link, 'grace')]
      await sql.query(
        'UPDATE lab_projects SET edited_at = \'2026-12-26 11:00:00.5\' WHERE project_id = ?', [ada])
      expect((await describeLab(id)).lab)
        .toMatchObject({ groups: 2, editedAt: '2026-12-26T11:00:00.500Z' })
      expect((await describeLab(other.id)).lab).toMatchObject({ groups: 0, editedAt: null })
    })
  })
})
