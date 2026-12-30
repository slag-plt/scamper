// @vitest-environment node

// Projects as pages ask for them (#903), in memory and against a real MariaDB (which is
// skipped without one, see mariadb-stores.test.ts). What becomes of files that are open
// is documents.test.ts's business.

import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { API_ROOT, route, type Stores } from '../../server/src/api'
import { memoryStores } from '../../server/src/store'
import type { Access, ProjectEntry, Sharing } from '../../src/fs/projects'
import type { HistoryIndex } from '../../src/history/history'
import { DATABASE_URL, emptyDatabase, storesIn } from './database'

let sql: SqlPool

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('projects %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    let stores: Stores

    beforeAll(async () => {
      if (!isMariaDb) return
      sql = await emptyDatabase('projects', [])
      await sql.query('INSERT INTO user (id, name) VALUES (\'ada\', \'ada\'), (\'grace\', \'grace\')')
    })

    afterEach(() => { vi.restoreAllMocks() })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    beforeEach(async () => {
      if (isMariaDb) await sql.query('DELETE FROM projects')
      stores = isMariaDb ? storesIn(sql) : memoryStores()
    })

    /** Asks for `path` as Ada. */
    const send = (method: string, path: string, body?: unknown, userId = 'ada') =>
      route({ method, path: API_ROOT + path, body, now: new Date(), userId }, stores)

    const listOf = async (userId = 'ada') =>
      ((await send('GET', '/projects', undefined, userId)).body as { projects: ProjectEntry[] })
        .projects

    async function scratch(userId = 'ada'): Promise<string> {
      return (await listOf(userId)).find(({ isScratch }) => isScratch)?.id ?? 'none'
    }

    async function make(name: string, from?: unknown, userId = 'ada'): Promise<string> {
      const { status, body } = await send('POST', '/projects', { name, from }, userId)
      expect(status).toBe(200)
      return (body as { id: string }).id
    }

    const save = async (project: string, name: string, contents: string) => {
      const path = `/projects/${project}/fs/files/${encodeURIComponent(name)}`
      expect((await send('PUT', path, new TextEncoder().encode(contents))).status).toBe(204)
    }

    /** @returns what the files of a project hold, by name */
    async function filesIn(project: string): Promise<Record<string, string>> {
      const { body } = await send('GET', `/projects/${project}/fs/files`)
      const { files } = body as { files: { name: string }[] }
      return Object.fromEntries(await Promise.all(files.map(async ({ name }) => {
        const path = `/projects/${project}/fs/files/${encodeURIComponent(name)}`
        return [name, new TextDecoder().decode((await send('GET', path)).bytes)] as const
      })))
    }

    const sleep = () => new Promise((resolve) => setTimeout(resolve, 5))

    describe('the list', () => {
      test('always has one\'s own Scratch, and nobody else\'s projects', async () => {
        await make('Lab', undefined, 'grace')
        expect(await listOf()).toEqual([{
          id: await scratch(), name: 'Scratch', owner: 'ada', role: 'owner', others: [],
          isScratch: true, isArchived: false, changedAt: expect.any(String) as string,
        }])
      })

      test('starts with what was last changed', async () => {
        const [first, second] = [await make('First'), await make('Second')]
        await sleep()
        await save(first, 'a.scm', 'one')
        await sleep()
        await save(await scratch(), 'a.scm', 'one')
        expect((await listOf()).map(({ id }) => id)).toEqual([await scratch(), first, second])
      })

      test('starts with a project just made, however old the file that moved into it', async () => {
        await save(await scratch(), 'a.scm', 'last month')
        await sleep()
        await make('Other')
        await sleep()
        const from = { project: await scratch(), folder: '', names: [], move: 'a.scm' }
        const lab = await make('Lab', from)
        expect((await listOf())[0].id).toBe(lab)
        // And a copy is as new as when it was made.
        await sleep()
        const other = await make('Other')
        await sleep()
        await make('Last')
        await sleep()
        const copy = { project: lab, folder: '', names: ['a.scm'] }
        await send('POST', `/projects/${other}/files`, { from: copy })
        expect((await listOf())[0].id).toBe(other)
      })

      test('has two projects of the same name', async () => {
        await Promise.all([make('Lab'), make('Lab')])
        expect((await listOf()).filter(({ name }) => name === 'Lab')).toHaveLength(2)
      })
    })

    test('a file is in one project only', async () => {
      const lab = await make('Lab')
      await save(lab, 'a.scm', 'in the lab')
      await save(await scratch(), 'a.scm', 'in Scratch')
      expect(await filesIn(lab)).toEqual({ 'a.scm': 'in the lab' })
      expect(await filesIn(await scratch())).toEqual({ 'a.scm': 'in Scratch' })
    })

    test('has the history of its own files', async () => {
      const lab = await make('Lab')
      const path = '/history/files/a.scm'
      await send('POST', `/projects/${lab}${path}`, { contents: 'one', force: true })
      const { snapshots } =
        (await send('GET', `/projects/${lab}${path}`)).body as HistoryIndex
      expect(snapshots).toHaveLength(1)
      expect((await send('GET', `/projects/${await scratch()}${path}`)).body)
        .toEqual({ snapshots: [] })
    })

    test('opens a file of its own live', async () => {
      const lab = await make('Lab')
      await save(lab, 'a.scm', 'one')
      const opened = await send('POST', `/projects/${lab}/documents`, { name: 'a.scm' })
      expect(opened.status).toBe(200)
      const { docId } = opened.body as { docId: string }
      expect(await stores.documents.projectOf(docId)).toBe(lab)
      const elsewhere = `/projects/${await scratch()}/documents`
      expect((await send('POST', elsewhere, { name: 'a.scm' })).status).toBe(404)
    })

    test('is not there for anyone else', async () => {
      const lab = await make('Lab')
      await save(lab, 'a.scm', 'one')
      const attempts: [string, string, unknown?][] = [
        ['GET', '/fs/files'],
        ['GET', '/fs/files/a.scm'],
        ['PUT', '/fs/files/a.scm', new TextEncoder().encode('two')],
        ['DELETE', '/fs/files/a.scm'],
        ['POST', '/fs/rename', { from: 'a.scm', to: 'b.scm' }],
        ['GET', '/history/files'],
        ['POST', '/history/files/a.scm', { contents: 'two', force: true }],
        ['POST', '/documents', { name: 'a.scm' }],
        ['POST', '/files', { from: { project: lab, folder: '', names: [] } }],
        ['PATCH', '', { name: 'Mine' }],
        ['PUT', '/archived'],
        ['DELETE', ''],
        ['GET', '/sharing'],
        ['DELETE', '/sharing'],
        ['PUT', '/sharing/links/edit'],
        ['DELETE', '/sharing/members/ada'],
        ['DELETE', '/membership'],
      ]
      for (const id of [lab, await scratch(), 'none']) {
        for (const [method, path, body] of attempts) {
          const { status } = await send(method, `/projects/${id}${path}`, body, 'grace')
          expect(status, `${method} ${path}`).toBe(404)
        }
      }
      expect(await filesIn(lab)).toEqual({ 'a.scm': 'one' })
    })

    test('is renamed, archived and deleted, which a Scratch project is not', async () => {
      const lab = await make('Lab')
      await save(lab, 'a.scm', 'one')
      const entry = async () => (await listOf()).find(({ id }) => id === lab)
      const changes: [string, string, unknown?][] = [
        ['PATCH', '', { name: ' Lab 3 ' }], ['PUT', '/archived'], ['DELETE', '/archived'],
        ['PUT', '/archived'], ['PUT', '/archived'],
      ]
      for (const [method, path, body] of changes) {
        expect((await send(method, `/projects/${lab}${path}`, body)).status).toBe(204)
        expect((await send(method, `/projects/${await scratch()}${path}`, body)).status).toBe(403)
      }
      expect(await entry()).toMatchObject({ name: 'Lab 3', isArchived: true })
      expect((await send('DELETE', `/projects/${lab}/archived`)).status).toBe(204)
      expect(await entry()).toMatchObject({ isArchived: false })

      expect((await send('DELETE', `/projects/${lab}`)).status).toBe(204)
      expect((await send('DELETE', `/projects/${await scratch()}`)).status).toBe(403)
      expect((await listOf()).map(({ id }) => id)).toEqual([await scratch()])
      expect((await send('GET', `/projects/${lab}/fs/files`)).status).toBe(404)
      expect(await stores.files.list(lab)).toEqual([])
    })

    test('is not there for what comes just after it is deleted', async () => {
      const lab = await make('Lab')
      await stores.projects.remove(lab)
      // As when it still was as the request arrived.
      vi.spyOn(stores.projects, 'roleOf').mockResolvedValue('owner')
      const path = `/projects/${lab}`
      const attempts: [string, string, unknown][] = [
        ['PUT', '/fs/files/a.scm', new TextEncoder().encode('two')],
        ['POST', '/history/files/a.scm', { contents: 'two', force: true }],
      ]
      for (const [method, what, body] of attempts) {
        expect((await send(method, path + what, body)).status, what).toBe(404)
      }
    })

    test('needs a name that can be read', async () => {
      const lab = await make('x'.repeat(255))
      for (const name of [undefined, 7, '', '  ', 'x'.repeat(256)]) {
        expect((await send('POST', '/projects', { name })).status).toBe(400)
        expect((await send('PATCH', `/projects/${lab}`, { name })).status).toBe(400)
      }
      expect(await listOf()).toHaveLength(2)
    })

    describe('that is shared', () => {
      let lab: string

      beforeEach(async () => {
        lab = await make('Lab')
        await save(lab, 'a.scm', 'one')
        await send('POST', `/projects/${lab}/history/files/a.scm`, { contents: 'zero', force: true })
      })

      const sharing = async (method = 'GET', path = '') =>
        (await send(method, `/projects/${lab}/sharing${path}`)).body as Sharing

      /** Has Grace follow a link to the project. */
      async function join(access: Access) {
        const { links } = await sharing('PUT', `/links/${access}`)
        expect(await send('POST', '/projects/join', { link: links[access] }, 'grace'))
          .toEqual({ status: 200, body: { id: lab } })
      }

      test('its owner makes a link, and each change answers who has the project', async () => {
        expect(await sharing()).toEqual({ links: {}, members: [] })
        await join('edit')
        const members = [{ id: 'grace', name: 'grace', access: 'edit' }]
        expect(await sharing()).toEqual({ links: { edit: expect.any(String) as string }, members })
        expect(await sharing('DELETE', '/links/edit')).toEqual({ links: {}, members })
        expect(await sharing('DELETE', '/members/grace')).toEqual({ links: {}, members: [] })
        await join('view')
        expect(await sharing('DELETE')).toEqual({ links: {}, members: [] })
        expect(await listOf('grace')).toHaveLength(1)
      })

      const yes = [200, 204]
      const cases: [string, string, unknown, typeof yes | 403, typeof yes | 403][] = [
        // What one asks for, and what comes of it for those who may edit, and may view.
        ['GET', '/fs/files', undefined, yes, yes],
        ['GET', '/fs/files/a.scm', undefined, yes, yes],
        ['POST', '/documents', { name: 'a.scm' }, yes, yes],
        ['PUT', '/archived', undefined, yes, yes],
        ['GET', '/history/files', undefined, yes, 403],
        ['GET', '/history/files/a.scm', undefined, yes, 403],
        ['POST', '/history/files/a.scm', { contents: 'x', force: true }, yes, 403],
        ['POST', '/history/files/a.scm/has', { contents: 'x' }, yes, 403],
        ['PUT', '/fs/files/b.scm', new TextEncoder().encode('two'), yes, 403],
        ['POST', '/fs/rename', { from: 'b.scm', to: 'c.scm' }, yes, 403],
        ['DELETE', '/fs/files/c.scm', undefined, yes, 403],
        ['PATCH', '', { name: 'Mine' }, 403, 403],
        ['DELETE', '', undefined, 403, 403],
        ['GET', '/sharing', undefined, 403, 403],
        ['DELETE', '/sharing', undefined, 403, 403],
        ['PUT', '/sharing/links/edit', undefined, 403, 403],
        ['DELETE', '/sharing/members/grace', undefined, 403, 403],
        ['DELETE', '/membership', undefined, yes, yes],
      ]

      test.each(['edit', 'view'] as const)('may be used by whoever may %s it', async (access) => {
        await join(access)
        for (const [method, path, body, forEdit, forView] of cases) {
          const { status } = await send(method, `/projects/${lab}${path}`, body, 'grace')
          const expected = access === 'edit' ? forEdit : forView
          expect([expected].flat(), `${method} ${path}`).toContain(status)
        }
        expect(await listOf('grace')).toHaveLength(1)
        expect(await filesIn(lab)).toEqual({ 'a.scm': 'one' })
      })

      test('takes copies from those who may edit, and gives them to those who may view', async () => {
        await join('view')
        const mine = await make('Mine', { project: lab, folder: '', names: ['a.scm'] }, 'grace')
        expect(await stores.files.list(mine)).toHaveLength(1)
        await send('PUT', `/projects/${mine}/fs/files/b.scm`, new TextEncoder().encode('two'), 'grace')
        const add = () => send('POST', `/projects/${lab}/files`,
          { from: { project: mine, folder: '', names: ['b.scm'] } }, 'grace')
        expect((await add()).status).toBe(403)
        await join('edit')
        expect((await add()).status).toBe(204)
        expect(await filesIn(lab)).toEqual({ 'a.scm': 'one', 'b.scm': 'two' })
      })

      test('is not changed by a request of someone who lost it meanwhile', async () => {
        await join('edit')
        const { projects } = stores
        const roleOf = projects.roleOf.bind(projects)
        const path = `/projects/${lab}/fs/files/a.scm`
        const saveAs = async (change: () => Promise<unknown>) => {
          // Once it is let in, and before it gets its turn.
          vi.spyOn(projects, 'roleOf').mockImplementationOnce(async (...args) => {
            const role = await roleOf(...args)
            await change()
            return role
          })
          return (await send('PUT', path, new TextEncoder().encode('two'), 'grace')).status
        }
        expect(await saveAs(async () => {
          await sharing('DELETE', '/members/grace')
          await join('view')
        })).toBe(403)
        await join('edit')
        expect(await saveAs(() => sharing('DELETE', '/members/grace'))).toBe(404)
        expect(await filesIn(lab)).toEqual({ 'a.scm': 'one' })
      })

      test('gives up no file to those who may edit it', async () => {
        await join('edit')
        const from = { project: lab, folder: '', names: [], move: 'a.scm' }
        expect((await send('POST', '/projects', { name: 'Mine', from }, 'grace')).status).toBe(403)
        expect(await filesIn(lab)).toEqual({ 'a.scm': 'one' })
      })

      test('is not deleted before its owner has stopped sharing it', async () => {
        await join('view')
        expect((await send('DELETE', `/projects/${lab}`)).status).toBe(409)
        expect((await send('DELETE', `/projects/${lab}/membership`)).status).toBe(403)
        await sharing('DELETE')
        expect((await send('DELETE', `/projects/${lab}`)).status).toBe(204)
      })

      test('has only the links and routes that there are', async () => {
        const at = `/projects/${lab}/sharing`
        for (const path of ['/links', '/links/own', '/links/edit/x', '/members', '/other']) {
          expect((await send('GET', at + path)).status, path).toBe(404)
        }
        for (const [method, path] of [['POST', ''], ['GET', '/links/edit'], ['PUT', '/members/ada']]) {
          expect((await send(method, at + path)).status, path).toBe(405)
        }
        for (const path of ['/projects/link', '/projects/join']) {
          expect((await send('POST', path, { link: 'none' })).status, path).toBe(404)
          expect((await send('POST', path, {})).status, path).toBe(400)
          expect((await send('GET', path)).status, path).toBe(405)
        }
        expect((await send('PUT', `/projects/${await scratch()}/sharing/links/edit`)).status).toBe(403)
      })
    })

    describe('made from files', () => {
      let home: string

      beforeEach(async () => {
        home = await scratch()
        await save(home, 'labs/lab1.scm', 'the lab')
        await save(home, 'labs/helper.scm', 'a helper')
        await save(home, 'data.csv', '1,2')
      })

      const from = (more: object) =>
        ({ project: home, folder: 'labs', names: ['labs/helper.scm', 'data.csv'], ...more })

      test('has them without their folder, and the one that moves is gone from Scratch', async () => {
        await send('POST', `/projects/${home}/history/files/labs%2Flab1.scm`,
          { contents: 'before', force: true })
        const lab = await make('lab1', from({ move: 'labs/lab1.scm' }))
        expect(await filesIn(lab)).toEqual({
          'lab1.scm': 'the lab', 'helper.scm': 'a helper', 'data.csv': '1,2',
        })
        expect(await filesIn(home)).toEqual({ 'labs/helper.scm': 'a helper', 'data.csv': '1,2' })
        const { snapshots } =
          (await send('GET', `/projects/${lab}/history/files/lab1.scm`)).body as HistoryIndex
        // The one from when it was saved, and the one that was asked for.
        expect(snapshots).toHaveLength(2)
      })

      test('is not made if a file is missing, or two would have one name', async () => {
        await save(home, 'helper.scm', 'another')
        const missing = { ...from({ move: 'labs/lab1.scm' }), names: ['none.scm'] }
        const twice = from({ names: ['labs/helper.scm', 'helper.scm'] })
        expect((await send('POST', '/projects', { name: 'a', from: missing })).status).toBe(404)
        expect(await send('POST', '/projects', { name: 'a', from: twice }))
          .toMatchObject({ status: 409, body: { taken: 'helper.scm' } })
        expect(await listOf()).toHaveLength(1)
        expect(Object.keys(await filesIn(home))).toHaveLength(4)
      })

      /** Has the next connection to the database commit as `commit` does. */
      function committing(commit: (really: () => Promise<void>) => Promise<void>) {
        const connect = sql.getConnection.bind(sql)
        vi.spyOn(sql, 'getConnection').mockImplementationOnce(async () => {
          const connection = await connect()
          const really = connection.commit.bind(connection)
          vi.spyOn(connection, 'commit').mockImplementation(() => commit(really))
          return connection
        })
      }

      test.runIf(isMariaDb)('nor if the database fails halfway', async () => {
        committing(() => Promise.reject(new Error('away')))
        const all = from({ move: 'labs/lab1.scm' })
        await expect(send('POST', '/projects', { name: 'a', from: all })).rejects.toThrow('away')
        expect(await listOf()).toHaveLength(1)
        expect(Object.keys(await filesIn(home))).toHaveLength(3)
      })

      test.runIf(isMariaDb)('keeps what moved if only the answer to it is lost', async () => {
        committing(async (really) => {
          await really()
          throw new Error('lost')
        })
        const all = from({ move: 'labs/lab1.scm' })
        await expect(send('POST', '/projects', { name: 'a', from: all })).rejects.toThrow('lost')
        const lab = (await listOf()).find(({ name }) => name === 'a')?.id ?? 'none'
        expect(await filesIn(lab)).toMatchObject({ 'lab1.scm': 'the lab' })
      })

      test.runIf(isMariaDb)('is made at the next try if another gets in the way', async () => {
        const connect = sql.getConnection.bind(sql)
        vi.spyOn(sql, 'getConnection').mockImplementationOnce(async () => {
          const connection = await connect()
          const deadlock = Object.assign(new Error('deadlock'), { errno: 1213 })
          vi.spyOn(connection, 'query').mockRejectedValue(deadlock)
          return connection
        })
        expect(await filesIn(await make('lab1', from({})))).toHaveProperty(['helper.scm'])
      })

      test('cannot have a file twice, moved and copied', async () => {
        const twice = from({ names: ['labs/lab1.scm'], move: 'labs/lab1.scm' })
        expect(await send('POST', '/projects', { name: 'a', from: twice }))
          .toMatchObject({ status: 409, body: { taken: 'lab1.scm' } })
        expect(await filesIn(home)).toHaveProperty(['labs/lab1.scm'])
      })

      test('moves files out of nothing but one\'s own Scratch', async () => {
        const lab = await make('Lab', from({}))
        const move = { project: lab, folder: '', names: [], move: 'data.csv' }
        expect((await send('POST', '/projects', { name: 'a', from: move })).status).toBe(403)
        expect((await send('POST', `/projects/${home}/files`, { from: move })).status).toBe(400)
        // Nor anything out of the projects of others.
        for (const more of [{}, { move: 'labs/lab1.scm' }]) {
          const { status } = await send('POST', '/projects', { name: 'a', from: from(more) }, 'grace')
          expect([403, 404]).toContain(status)
        }
        expect(Object.keys(await filesIn(lab))).toHaveLength(2)
        expect(await listOf('grace')).toHaveLength(1)
      })

      test('takes more of them later, but replaces none', async () => {
        const lab = await make('Lab')
        const add = (names: string[]) =>
          send('POST', `/projects/${lab}/files`, { from: from({ names }) })
        expect((await add(['labs/helper.scm'])).status).toBe(204)
        await save(lab, 'helper.scm', 'changed')
        expect(await add(['data.csv', 'labs/helper.scm']))
          .toMatchObject({ status: 409, body: { taken: 'helper.scm' } })
        expect(await filesIn(lab)).toEqual({ 'helper.scm': 'changed' })
      })

      test('copies nothing from itself over itself', async () => {
        const add = await send('POST', `/projects/${home}/files`, { from: from({ names: ['data.csv'] }) })
        expect(add.status).toBe(409)
        expect(await filesIn(home)).toMatchObject({ 'data.csv': '1,2' })
      })

      test('takes at most 1,000 of them at once', async () => {
        const names = Array.from({ length: 1000 }, (_, i) => `${i.toString()}.scm`)
        const from = await scratch()
        const copy = (names: string[]) =>
          send('POST', '/projects', { name: 'Copy', from: { project: from, folder: '', names } })
        const { status, body } = await copy([...names, 'one more.scm'])
        expect([status, body]).toEqual(
          [413, { error: 'At most 1,000 files can be copied at once, and 100 MB of them' }])
        expect((await copy(names)).status).toBe(404)
        // As many as a project can have.
        for (const name of ['labs/lab1.scm', 'labs/helper.scm', 'data.csv']) {
          await send('DELETE', `/projects/${from}/fs/files/${encodeURIComponent(name)}`)
        }
        await Promise.all(names.map((name) => save(from, name, name)))
        expect((await copy(names)).status).toBe(200)
      })

      test('needs to be told which', async () => {
        for (const bad of [null, 7, {}, from({ names: 'a.scm' }), from({ names: [7] }),
          from({ move: 7 }), from({ folder: undefined })]) {
          expect((await send('POST', '/projects', { name: 'a', from: bad })).status).toBe(400)
          const path = `/projects/${home}/files`
          expect((await send('POST', path, { from: bad })).status).toBe(400)
        }
        expect(await listOf()).toHaveLength(1)
      })
    })
  })
})
