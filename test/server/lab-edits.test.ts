// @vitest-environment node

// What those who run a lab are told of its projects (#904): who has each, and when and where
// one of those last edited it. In memory and against a real MariaDB, as lab-routes.test.ts.

import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'

import { API_ROOT, route, type Stores } from '../../server/src/api'
import { MemoryLabStore } from '../../server/src/lab-store'
import { MariaDbLabStore } from '../../server/src/mariadb-labs'
import { MariaDbDocumentStore, mariaDbStores } from '../../server/src/mariadb-stores'
import { MemoryDocumentStore, memoryStores } from '../../server/src/store'
import type { LabStore } from '../../server/src/stores'
import type { Group, LabDetail } from '../../src/fs/labs'
import type { Access, JoinedProject, ProjectEntry } from '../../src/fs/projects'
import { editTo, textIn } from '../../src/live/text'
import { required } from '../dom'
import { DATABASE_URL, emptyDatabase } from './database'

/** The ids of everyone here, which are also their names. Hart is the instructor. */
const EVERYONE = ['hart', 'ada', 'grace', 'cleo', 'dan', 'eve', 'finn']

let sql: SqlPool

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('the projects of a lab %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    // In memory, an id is the address too.
    const addressOf = (id: string) => isMariaDb ? `${id}@example.edu` : id
    const labStore = (isMariaDb ? MariaDbLabStore : MemoryLabStore).prototype
    let stores: Stores
    let lab: string
    let link: string
    /** Ada's, with the two files that she started with. */
    let project: string

    beforeAll(async () => {
      if (!isMariaDb) return
      sql = await emptyDatabase('lab_edits', [])
      for (const id of EVERYONE) {
        await sql.query(
          'INSERT INTO user (id, name, email) VALUES (?, ?, ?)', [id, id, addressOf(id)])
      }
      await sql.query('INSERT INTO instructors (user_id) VALUES (\'hart\')')
    })

    afterEach(() => { vi.restoreAllMocks() })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    beforeEach(async () => {
      if (isMariaDb) {
        for (const table of ['labs', 'projects']) await sql.query(`DELETE FROM ${table}`)
      }
      stores = isMariaDb ? mariaDbStores(sql) : memoryStores(['hart'])
      const { id: starter } = await ask('POST', '/projects', 'hart', { name: 'Starter' }) as Started
      await save(starter, 'a.scm', 'one two', 'hart')
      await save(starter, 'b.scm', '; b', 'hart')
      const made = await stores.labs.create('hart', 'Lab 3', starter)
      ;({ id: lab } = required(made, 'the lab'))
      link = made?.link ?? ''
      project = await start('ada')
    })

    /** Asks for `path` as `userId`, which has to work, and @returns the answer. */
    async function ask(method: string, path: string, userId: string, body?: unknown) {
      const { status, body: answer } = await send(method, path, userId, body)
      expect([path, status]).toEqual([path, answer === undefined ? 204 : 200])
      return answer
    }

    const send = (method: string, path: string, userId: string, body?: unknown) =>
      route({ method, path: API_ROOT + path, body, client: 'test', now: new Date(), userId }, stores)

    const start = async (userId: string) =>
      ((await ask('POST', '/labs/start', userId, { link })) as Started).id

    const save = (id: string, name: string, contents: string, userId: string) =>
      ask('PUT', `/projects/${id}/fs/files/${name}`, userId, Buffer.from(contents))

    /** Has someone follow a link to a project. */
    async function join(id: string, userId: string, access: Access = 'edit') {
      await stores.shares.addLink(id, access)
      const secret = (await stores.shares.sharingOf(id)).links[access]
      return await ask('POST', '/projects/join', userId, { link: secret }) as JoinedProject
    }

    const groups = async () => ((await ask('GET', `/labs/${lab}`, 'hart')) as LabDetail).groups
    const group = async (id = project): Promise<Group> =>
      required((await groups()).find((each) => each.id === id), 'the group')

    const projectsOf = async (userId: string) =>
      ((await ask('GET', '/projects', userId)) as { projects: ProjectEntry[] }).projects
        .filter(({ isScratch }) => !isScratch).map(({ id }) => id)

    /** Opens a file live, as when the first page does. */
    async function open(name: string, projectId = project) {
      const opened = await stores.documents.open({ projectId, name })
      if (typeof opened !== 'object') throw new Error('It did not open')
      const { docId } = opened
      const document = new Y.Doc()
      const onEnded = vi.fn()
      await stores.documents.load(docId, document, {
        onStored: vi.fn(),
        onRenamed: vi.fn(),
        onFilesChanged: vi.fn(),
        onAccessChanged: vi.fn(),
        onEnded,
      }, (origin) => typeof origin === 'string' ? origin : undefined)
      const text = textIn(document)
      return {
        docId,
        onEnded,
        type: (contents: string, author = 'ada') => {
          document.transact(() => { editTo(text, contents) }, author)
        },
        store: () => stores.documents.store(docId),
        /** @returns the text up to `place` */
        before: (place: string | null) => {
          const position = Y.createRelativePositionFromJSON(JSON.parse(place ?? ''))
          const found = Y.createAbsolutePositionFromRelativePosition(position, document)
          return text.toJSON().slice(0, found?.index)
        },
      }
    }

    /** Lets the clock go on, so that what is done next is later. */
    const wait = () => new Promise((resolve) => setTimeout(resolve, 5))

    // ---------- who has them ----------

    test('are listed with who may edit them, by the names of their owners', async () => {
      const second = await start('grace')
      await join(second, 'dan')
      await wait()
      await join(second, 'cleo')
      await join(project, 'cleo', 'view')
      const nothing = { editedAt: null, file: null, doc: null, place: null }
      const personOf = (name: string) => ({ id: name, name, email: addressOf(name) })
      const startedAt = expect.stringMatching(/^\d{4}-.*Z$/) as string
      expect(await groups()).toEqual([
        { ...nothing, id: project, startedAt, people: [personOf('ada')] },
        {
          ...nothing, id: second, startedAt,
          people: ['grace', 'dan', 'cleo'].map(personOf),
        },
      ])
      const { id: empty } = required(await stores.labs.create('hart', 'Lab 4', null), 'the lab')
      expect(((await ask('GET', `/labs/${empty}`, 'hart')) as LabDetail).groups).toEqual([])
    })

    test('stay in that order, whoever started first', async () => {
      for (const userId of ['finn', 'dan', 'eve', 'cleo', 'grace']) await start(userId)
      expect((await groups()).map(({ people: [{ name }] }) => name))
        .toEqual(['ada', 'cleo', 'dan', 'eve', 'finn', 'grace'])
    })

    test('may be watched by those who run it, and no other projects', async () => {
      const other = required(await stores.labs.create('hart', 'Lab 4', null), 'the lab')
      const { id: plain } = await ask('POST', '/projects', 'hart', { name: 'Plain' }) as Started
      expect(await stores.labs.mayWatch('hart', lab, project)).toBe(true)
      for (const [userId, id, projectId] of [
        ['ada', lab, project], ['hart', other.id, project], ['hart', lab, plain], ['hart', lab, ''],
      ]) {
        expect(await stores.labs.mayWatch(userId, id, projectId)).toBe(false)
      }
    })

    // ---------- the last edit ----------

    const at = () => `/projects/${project}`
    const scratchOf = (userId: string) => stores.projects.scratchOf(userId)

    /** What one can do to the files of a project, and the file that they last edited then. */
    const WAYS: [string, (userId: string) => Promise<unknown>, string | null][] = [
      ['saves a file', (userId) => save(project, 'a.scm', 'two', userId), 'a.scm'],
      ['makes a file', (userId) => save(project, 'new.scm', '', userId), 'new.scm'],
      ['saves what is no text', (userId) =>
        ask('PUT', `${at()}/fs/files/a.scm`, userId, Buffer.from([0xff])), 'a.scm'],
      ['renames a file', (userId) =>
        ask('POST', `${at()}/fs/rename`, userId, { from: 'a.scm', to: 'c.scm' }), null],
      ['deletes a file', (userId) => ask('DELETE', `${at()}/fs/files/a.scm`, userId), null],
      ['copies files in', async (userId) => {
        const scratch = await scratchOf(userId)
        await save(scratch, 'more.scm', '', userId)
        const from = { project: scratch, folder: '', names: ['more.scm'] }
        await ask('POST', `${at()}/files`, userId, { from })
      }, null],
    ]

    describe.each([
      ['its owner', 'ada'],
      ['a partner', 'grace'],
      ['an instructor', 'hart'],
    ])('are edited once %s', (_, userId) => {
      test.each(WAYS.flatMap(([what, change, file]) => [
        { what, change, file, isOpen: false },
        { what, change, file, isOpen: true },
      ]))('$what, with it open: $isOpen', async ({ change, file, isOpen }) => {
        if (userId === 'grace') await join(project, 'grace')
        // Which makes no student of an instructor.
        if (userId === 'hart') await join(project, 'hart', 'view')
        if (isOpen) await open('a.scm')
        const before = Date.now()
        await change(userId)
        const { editedAt, file: edited, place } = await group()
        const { lab: { editedAt: inList } } = await ask('GET', `/labs/${lab}`, 'hart') as LabDetail
        expect(inList).toBe(editedAt)
        if (userId === 'hart') {
          expect([editedAt, edited, place]).toEqual([null, null, null])
        } else {
          expect(edited).toBe(file)
          expect(new Date(editedAt ?? 0).getTime()).toBeGreaterThanOrEqual(before)
          expect(new Date(editedAt ?? 0).getTime()).toBeLessThanOrEqual(Date.now())
        }
      })
    })

    test('are edited, in the list of labs, when the last of them is', async () => {
      const second = await start('grace')
      await save(second, 'a.scm', 'two', 'grace')
      await wait()
      await save(project, 'a.scm', 'two', 'ada')
      const [entry] = await stores.labs.list('hart')
      expect(entry.editedAt).toBe((await group()).editedAt)
      expect(entry.editedAt).not.toBe((await group(second)).editedAt)
    })

    test.each<[string, number, () => Promise<{ status: number }>]>([
      ['a save over something else', 412, () => route({
        method: 'PUT',
        path: `${API_ROOT}${at()}/fs/files/a.scm`,
        body: Buffer.from('two'),
        ifMatch: '"0"',
        client: 'test',
        now: new Date(),
        userId: 'ada',
      }, stores)],
      ['a new name for a file that is not there', 404, () =>
        send('POST', `${at()}/fs/rename`, 'ada', { from: 'none.scm', to: 'c.scm' })],
      ['deleting a file that is not there', 404, () =>
        send('DELETE', `${at()}/fs/files/none.scm`, 'ada')],
      ['a copy of a file that is there', 409, async () => {
        const scratch = await scratchOf('ada')
        await save(scratch, 'a.scm', '', 'ada')
        const from = { project: scratch, folder: '', names: ['a.scm'] }
        return send('POST', `${at()}/files`, 'ada', { from })
      }],
    ])('are not edited by %s, which is refused', async (_, status, change) => {
      expect((await change()).status).toBe(status)
      expect((await group()).editedAt).toBeNull()
    })

    test('are not edited by what was typed and cannot be stored', async () => {
      const file = await open('a.scm')
      file.type('one, two')
      vi.spyOn((isMariaDb ? MariaDbDocumentStore : MemoryDocumentStore).prototype, 'save')
        .mockRejectedValueOnce(new Error('away'))
      await expect(file.store()).rejects.toThrow('away')
      expect((await group()).editedAt).toBeNull()
    })

    test('have what is typed while the edit before it is noted', async () => {
      const file = await open('a.scm')
      file.type('one, two')
      vi.spyOn(labStore, 'noteEdit').mockImplementationOnce(async function (this: LabStore, edit) {
        await wait()
        file.type('one, two, three')
        return this.noteEdit(edit)
      })
      await file.store()
      await file.store()
      expect(file.before((await group()).place)).toBe('one, two, three')
    })

    test('have the place where a student last typed, wherever that is by now', async () => {
      const file = await open('a.scm')
      file.type('one and two')
      // Not before it is stored.
      expect((await group()).editedAt).toBeNull()
      await file.store()
      const { file: name, doc, place, editedAt } = await group()
      expect([name, doc, file.before(place)]).toEqual(['a.scm', file.docId, 'one and '])

      // What an instructor types is not that, but moves it.
      await wait()
      file.type('; mine\none and two', 'hart')
      await file.store()
      expect(await group()).toMatchObject({ editedAt, place })
      expect(file.before(place)).toBe('; mine\none and ')
      file.type('; mine\none and my two', 'hart')
      expect(file.before(place)).toBe('; mine\none and ')
      file.type('; mine\none two')
      await file.store()
      expect(file.before((await group()).place)).toBe('; mine\none ')
    })

    test('have the last place, if several changed at once', async () => {
      const file = await open('a.scm')
      await save(project, 'a.scm', '1 one 2 two 3', 'ada')
      expect(file.before((await group()).place)).toBe('1 one 2 two 3')
    })

    test('have the last of several who typed before it is stored', async () => {
      await join(project, 'grace')
      const file = await open('a.scm')
      file.type('one, two', 'grace')
      file.type('one, two!', 'ada')
      await wait()
      file.type('zero, one, two!', 'grace')
      file.type('zero, one, two!; hart', 'hart')
      await file.store()
      expect(file.before((await group()).place)).toBe('zero, ')
    })

    test('are edited also if nothing is left of that', async () => {
      const file = await open('a.scm')
      file.type('one two three')
      file.type('one two')
      await file.store()
      expect(await group()).toMatchObject({ file: 'a.scm', editedAt: expect.any(String) as string })
    })

    test('have the place of a file that was saved whole while it was open', async () => {
      const file = await open('a.scm')
      await save(project, 'a.scm', 'one, two', 'ada')
      expect(file.before((await group()).place)).toBe('one,')
      await wait()
      const before = await group()
      await save(project, 'a.scm', 'one, two!', 'hart')
      expect(await group()).toEqual(before)
    })

    test('keep the last file by another name, and have none once it is deleted', async () => {
      const file = await open('a.scm')
      file.type('one, two')
      await file.store()
      const { place } = await group()
      await stores.documents.leave(file.docId)
      await ask('POST', `${at()}/fs/rename`, 'ada', { from: 'a.scm', to: 'c.scm' })
      expect(await group()).toMatchObject({ file: 'c.scm', doc: file.docId, place })
      // Nor another one that gets its name.
      await ask('DELETE', `${at()}/fs/files/c.scm`, 'ada')
      await save(project, 'c.scm', '', 'hart')
      expect(await group()).toMatchObject({ file: null, doc: null, place: null })
      expect((await group()).editedAt).not.toBeNull()
    })

    test('keep the last file while an instructor saves it', async () => {
      await save(project, 'a.scm', 'one', 'ada')
      await save(project, 'a.scm', 'two', 'hart')
      expect(await group()).toMatchObject({ file: 'a.scm' })
    })

    test('do not go back to an edit that is stored after a later one', async () => {
      const [first, second] = [await open('a.scm'), await open('b.scm')]
      first.type('one, two')
      await wait()
      second.type('; c')
      await second.store()
      const noted = await group()
      await first.store()
      expect(await group()).toEqual(noted)
      expect(noted.file).toBe('b.scm')
    })

    test('are stored also if that cannot be noted, which is tried again', async () => {
      vi.spyOn(console, 'error').mockReturnValue()
      const note = vi.spyOn(labStore, 'noteEdit').mockRejectedValue(new Error('away'))
      const file = await open('a.scm')
      file.type('one, two')
      await file.store()
      await save(project, 'b.scm', 'saved', 'ada')
      const contents = async (name: string) =>
        new TextDecoder().decode(await stores.documents.read({ projectId: project, name }))
      expect([await contents('a.scm'), await contents('b.scm')]).toEqual(['one, two', 'saved'])
      expect((await group()).editedAt).toBeNull()

      note.mockRestore()
      // Also with a store that adds no version to the history.
      await stores.documents.store(file.docId, 'none')
      expect(await group()).toMatchObject({ file: 'a.scm' })
      const again = vi.spyOn(labStore, 'noteEdit')
      await stores.documents.leave(file.docId)
      expect(again).not.toHaveBeenCalled()
    })

    test('are the only ones for which edits are noted as they are typed', async () => {
      const scratch = await scratchOf('ada')
      await save(scratch, 'a.scm', 'one', 'ada')
      const file = await open('a.scm', scratch)
      const note = vi.spyOn(labStore, 'noteEdit')
      file.type('two')
      await file.store()
      expect(note).not.toHaveBeenCalled()
    })

    // ---------- working together ----------

    describe('after a student has joined a partner', () => {
      let theirs: string

      beforeEach(async () => { theirs = await start('grace') })

      test('have none of the student\'s own, if nothing has happened in that', async () => {
        const [file, other] = [await open('a.scm', theirs), await open('a.scm')]
        await stores.projects.rename(theirs, 'Grace\'s')
        expect(await join(project, 'grace')).toEqual({ id: project, replaced: 'Grace\'s' })
        expect(await projectsOf('grace')).toEqual([project])
        expect((await groups()).map(({ id }) => id)).toEqual([project])
        expect(file.onEnded).toHaveBeenCalledWith('gone')
        expect(other.onEnded).not.toHaveBeenCalled()
      })

      test.each<[string, () => Promise<unknown>]>([
        ['something was just typed in it', async () => {
          (await open('a.scm', theirs)).type('mine', 'grace')
        }],
        ['something was typed and stored', async () => {
          const file = await open('a.scm', theirs)
          file.type('mine', 'grace')
          await file.store()
        }],
        ['a file was saved', () => save(theirs, 'a.scm', 'mine', 'grace')],
        ['a file was renamed', () =>
          ask('POST', `/projects/${theirs}/fs/rename`, 'grace', { from: 'a.scm', to: 'c.scm' })],
        ['a file was deleted', () => ask('DELETE', `/projects/${theirs}/fs/files/a.scm`, 'grace')],
        ['a file was copied in', async () => {
          const scratch = await scratchOf('grace')
          await save(scratch, 'more.scm', '', 'grace')
          const from = { project: scratch, folder: '', names: ['more.scm'] }
          await ask('POST', `/projects/${theirs}/files`, 'grace', { from })
        }],
        ['somebody else has it', () => join(theirs, 'cleo', 'view')],
        ['an instructor has changed something', async () => {
          await wait()
          await save(theirs, 'a.scm', 'a hint', 'hart')
        }],
        ['an instructor is typing', async () => {
          await wait()
          ;(await open('a.scm', theirs)).type('a hint', 'hart')
        }],
      ])('have both if %s', async (_, happen) => {
        await happen()
        expect(await join(project, 'grace'))
          .toEqual({ id: project, own: { id: theirs, name: 'Lab 3' } })
        expect((await projectsOf('grace')).sort()).toEqual([project, theirs].sort())
      })

      test('have both if something was typed while that waited for something else', async () => {
        const file = await open('a.scm', theirs)
        vi.spyOn(labStore, 'removeUntouched').mockImplementationOnce(async () => {
          await wait()
          file.type('mine', 'grace')
          return false
        })
        const remove = () => stores.documents.removeUntouched(theirs, 'grace')
        expect(await Promise.all([remove(), remove()])).toEqual([false, false])
      })

      test('have both if another lab starts from it', async () => {
        // As when an instructor tries a lab, and makes the next one from that.
        const trial = await start('hart')
        const next = required(await stores.labs.create('hart', 'Lab 4', trial), 'the lab')
        expect(await join(project, 'hart')).toEqual({ id: project, own: { id: trial, name: 'Lab 3' } })
        expect((await stores.labs.find('hart', next.id))?.starter).toEqual({ id: trial, name: 'Lab 3' })
      })

      test('have none if another tab has removed it at the same moment', async () => {
        vi.spyOn(labStore, 'removeUntouched').mockImplementationOnce(
          async function (this: LabStore, ...which) {
            expect(await this.removeUntouched(...which)).toBe(true)
            return this.removeUntouched(...which)
          })
        expect(await join(project, 'grace')).toEqual({ id: project })
        expect(await projectsOf('grace')).toEqual([project])
      })

      test('have both if it was not to edit, or not for the first time', async () => {
        expect(await join(project, 'grace', 'view')).toEqual({ id: project })
        expect(await projectsOf('grace')).toHaveLength(2)
        expect(await join(project, 'grace')).toEqual({ id: project, replaced: 'Lab 3' })
        const again = await start('grace')
        expect(await join(project, 'grace')).toEqual({ id: project })
        // Nor for whoever follows the link to their own.
        expect(await join(project, 'ada')).toEqual({ id: project })
        expect((await groups()).map(({ id }) => id).sort()).toEqual([project, again].sort())
      })

      test('have both if that cannot be settled', async () => {
        vi.spyOn(console, 'error').mockReturnValue()
        vi.spyOn(labStore, 'removeUntouched').mockRejectedValue(new Error('away'))
        expect(await join(project, 'grace')).toEqual({ id: project })
        expect(await projectsOf('grace')).toHaveLength(2)
      })

      test('have both if something just typed cannot be noted', async () => {
        vi.spyOn(console, 'error').mockReturnValue()
        vi.spyOn(labStore, 'noteEdit').mockRejectedValue(new Error('away'))
        const file = await open('a.scm', theirs)
        file.type('mine', 'grace')
        file.type('one two', 'grace')
        expect(await join(project, 'grace')).toMatchObject({ own: { id: theirs } })
      })

      test('and not those of another lab, or of none', async () => {
        const other = required(await stores.labs.create('hart', 'Lab 4', null), 'the lab')
        const { id } = await ask('POST', '/labs/start', 'grace', { link: other.link }) as Started
        const { id: plain } = await ask('POST', '/projects', 'ada', { name: 'Plain' }) as Started
        expect(await join(plain, 'grace')).toEqual({ id: plain })
        await stores.projects.remove(theirs)
        expect(await join(project, 'grace')).toEqual({ id: project })
        expect((await projectsOf('grace')).sort()).toEqual([id, plain, project].sort())
      })

      test('are never both gone, whoever is first', async () => {
        await stores.shares.addLink(project, 'edit')
        await stores.shares.addLink(theirs, 'edit')
        const linkTo = async (id: string) => (await stores.shares.sharingOf(id)).links.edit ?? ''
        const [toAdas, toGraces] = [await linkTo(project), await linkTo(theirs)]
        const [joined, , ...late] = [
          ...await Promise.all([
            stores.shares.follow('grace', toAdas), stores.shares.follow('ada', toGraces),
          ]),
          await stores.shares.follow('grace', toAdas), await stores.shares.follow('ada', toGraces),
        ]
        const [adas, graces] = [await projectsOf('ada'), await projectsOf('grace')]
        // One way or the other, they have the same, and at least one.
        expect(adas.sort()).toEqual(graces.sort())
        expect(adas.length).toBeGreaterThan(0)
        expect([joined, ...late].filter((each) => each !== undefined).length).toBeGreaterThan(0)
      })
    })
  })
})

interface Started {
  id: string
}
