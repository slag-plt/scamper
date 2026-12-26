// @vitest-environment node

// Labs as those who run them ask for them (#904), in memory and against a real MariaDB
// (which is skipped without one, see mariadb-stores.test.ts). What the tables themselves
// allow is labs.test.ts's business.

import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { API_ROOT, route, type Stores } from '../../server/src/api'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import type { Instructor, LabDetail, LabEntry } from '../../src/fs/labs'
import { DATABASE_URL, emptyDatabase } from './database'

/** The ids of everyone here, which are also their names and addresses. */
const INSTRUCTORS = ['hart', 'sam', 'kim']
const EVERYONE = [...INSTRUCTORS, 'ada']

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
        stores = mariaDbStores(sql, true)
        setInstructor = (userId, isOne) => sql.query(
          isOne
            ? 'INSERT INTO instructors (user_id) VALUES (?)'
            : 'DELETE FROM instructors WHERE user_id = ?',
          [userId])
      } else {
        const memory = memoryStores(true)
        const { instructors } = memory.labStore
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

    const describeLab = async (id: string, userId = 'hart') =>
      (await send('GET', `/labs/${id}`, undefined, userId)).body as LabDetail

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
      expect(await describeLab(lab.id)).toEqual({ lab, staff: [] })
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
      expect(await stores.shares.follow('hart', link)).toBe(theirs)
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
      expect(await describeLab(lab.id)).toEqual({ lab, staff: [] })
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

    // Nobody can start one yet, so this only looks at how they are counted.
    test.runIf(isMariaDb)('it says how many have started, and who edited last', async () => {
      const [{ id }, other] = [await make(), await make('Other')]
      for (const [userId, edited] of [
        ['ada', '2026-12-26 10:00:00.5'], ['sam', '2026-12-26 11:00:00.5'], ['kim', null],
      ]) {
        await sql.query(
          `INSERT INTO lab_projects (project_id, lab_id, started_by, started_at, edited_at)
           VALUES (?, ?, ?, NOW(3), ?)`,
          [await makeProject('Lab 3', userId ?? undefined), id, userId, edited])
      }
      expect((await describeLab(id)).lab)
        .toMatchObject({ groups: 3, editedAt: '2026-12-26T11:00:00.500Z' })
      expect((await describeLab(other.id)).lab).toMatchObject({ groups: 0, editedAt: null })
    })
  })
})
