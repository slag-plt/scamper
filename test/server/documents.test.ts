// @vitest-environment node

// The owner of a file's text, in memory and against a real MariaDB (which is skipped
// without one, see mariadb-stores.test.ts). A page is only a Yjs document here: how
// edits travel is live-documents.test.ts's business.

import type { Pool as SqlPool, RowDataPacket } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'

import { fingerprint } from '../../src/fs/fs'
import { MERGE_WINDOW_MS } from '../../src/history/policy'
import { editTo, textIn } from '../../src/live/text'
import {
  DocumentEnded, Documents, MAX_NEW_LENGTH, MAX_PARTS,
} from '../../server/src/documents'
import { MAX_ACCOUNT_BYTES, MAX_FILES, MAX_PROJECTS, MIN_BYTES } from '../../server/src/limits'
import { MariaDbLabStore } from '../../server/src/mariadb-labs'
import {
  MariaDbDocumentStore,
  MariaDbFileStore,
  MariaDbHistoryStore,
  MariaDbProjects,
} from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import {
  OnlyToView,
  TooMuch,
  ProjectGone,
  type DocumentStore,
  type FileStore,
  type HistoryStore,
  type LabStore,
  type Projects,
} from '../../server/src/stores'
import { DATABASE_URL, emptyDatabase } from './database'
import { farApart } from './made-edits'

const ADA = 'user-ada'
const GRACE = 'user-grace'

const bytes = (contents: string) => new TextEncoder().encode(contents)
/** Without dropping a byte order mark, unlike the server. */
const decode = (contents: Uint8Array | undefined) =>
  contents && new TextDecoder('utf-8', { ignoreBOM: true }).decode(contents)

interface Storage {
  projects: Projects
  files: FileStore
  history: HistoryStore
  documents: DocumentStore
  labs: LabStore
}

let sql: SqlPool

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('documents %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    let storage: Storage
    let server: Documents

    beforeAll(async () => {
      if (isMariaDb) sql = await emptyDatabase('documents', [ADA, GRACE])
    })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    beforeEach(async () => {
      if (isMariaDb) {
        await sql.query('DELETE FROM files')
        await sql.query('DELETE FROM histories')
        storage = {
          projects: new MariaDbProjects(sql),
          files: new MariaDbFileStore(sql),
          history: new MariaDbHistoryStore(sql),
          documents: new MariaDbDocumentStore(sql),
          labs: new MariaDbLabStore(sql),
        }
      } else {
        const { projects, files, history, labStore, documentStore } = memoryStores()
        storage = { projects, files, history, documents: documentStore, labs: labStore }
        await projects.create({ id: ADA, ownerId: 'ada', name: 'Test' })
        await projects.create({ id: GRACE, ownerId: 'grace', name: 'Test' })
      }
      server = new Documents(storage)
    })

    afterEach(() => {
      vi.useRealTimers()
      vi.restoreAllMocks()
    })

    const put = (name: string, contents: string | Uint8Array) =>
      storage.files.write(
        ADA, name, typeof contents === 'string' ? bytes(contents) : contents)

    /** @returns what the database holds, whatever is loaded */
    const stored = async (name: string) => decode(await storage.files.read(ADA, name))

    /** @returns the versions of a file, newest first */
    async function versions(name: string): Promise<(string | null)[]> {
      const { snapshots } = await storage.history.index(ADA, name)
      return Promise.all(snapshots.map(({ id }) => storage.history.read(ADA, name, id)))
    }

    async function idOf(name: string, documents = server): Promise<string> {
      const opened = await documents.open({ projectId: ADA, name })
      if (typeof opened !== 'object') throw new Error(`Did not open: ${String(opened)}`)
      return opened.docId
    }

    /** Loads the document of a file, as when the first page opens it. */
    async function open(name: string, documents = server) {
      const docId = await idOf(name, documents)
      const document = new Y.Doc()
      const events: string[] = []
      const onFilesChanged = vi.fn()
      await documents.load(docId, document, {
        onStored: ({ fingerprint: print }) => {
          events.push(print === fingerprint(textIn(document).toJSON()) ? 'stored' : 'behind')
        },
        onRenamed: (to) => { events.push(`renamed ${to}`) },
        onFilesChanged,
        onAccessChanged: vi.fn(),
        onEnded: (why) => { events.push(why) },
      }, (origin) => typeof origin === 'string' ? origin : undefined)
      const text = textIn(document)
      return {
        onFilesChanged,
        docId,
        document,
        events,
        text: () => text.toJSON(),
        type: (contents: string, author?: string) => {
          document.transact(() => { editTo(text, contents) }, author)
        },
        store: (version?: 'forced') => documents.store(docId, version),
      }
    }

    /** Brings what each of two documents lacks to the other. */
    function sync(a: Y.Doc, b: Y.Doc) {
      Y.applyUpdate(a, Y.encodeStateAsUpdate(b))
      Y.applyUpdate(b, Y.encodeStateAsUpdate(a))
    }

    /** @returns a page that holds what `document` does now, and its own edits */
    function pageOf(document: Y.Doc) {
      const copy = new Y.Doc()
      Y.applyUpdate(copy, Y.encodeStateAsUpdate(document))
      return {
        document: copy,
        text: () => textIn(copy).toJSON(),
        type: (contents: string) => { editTo(textIn(copy), contents) },
      }
    }

    describe('opening', () => {
      test('leaves every byte of the file as it is', async () => {
        const windows = '\uFEFF(display 1)\r\n(display 2)\r\n'
        await put('a.scm', windows)
        const file = await open('a.scm')
        expect(file.text()).toBe('(display 1)\n(display 2)\n')
        await file.store()
        await server.leave(file.docId)
        expect(await stored('a.scm')).toBe(windows)
        expect(await versions('a.scm')).toEqual([])
      })

      test('makes one document, however many ask at once', async () => {
        await put('a.scm', 'one')
        // The second server is one that has not quite stopped yet.
        const other = new Documents(storage)
        const ids = await Promise.all(
          [server, other, server, other].map((documents) => idOf('a.scm', documents)))
        expect(new Set(ids).size).toBe(1)
        expect(await idOf('a.scm')).toBe(ids[0])
      })

      test('is refused for what is not a file of text', async () => {
        await put('a.png', 'one')
        await put('labs/.hidden', 'one')
        await put('latin.txt', new Uint8Array([0x63, 0x61, 0x66, 0xe9]))
        await put('large.txt', 'x'.repeat(MAX_NEW_LENGTH + 1))
        for (const name of ['a.png', 'labs/.hidden', 'latin.txt', 'large.txt']) {
          expect(await server.open({ projectId: ADA, name }), name).toBe('not-a-document')
        }
        expect(await server.open({ projectId: ADA, name: 'none.scm' })).toBeUndefined()
        expect(await server.open({ projectId: GRACE, name: 'a.png' })).toBeUndefined()
      })

      test('a document that has grown past the limit for new ones still opens', async () => {
        await put('a.txt', 'x')
        const file = await open('a.txt')
        file.type('x'.repeat(MAX_NEW_LENGTH + 1))
        await file.store()
        const later = await open('a.txt', new Documents(storage))
        expect(later.docId).toBe(file.docId)
        expect(later.text()).toHaveLength(MAX_NEW_LENGTH + 1)
      })

      test('makes one document, even if two servers do at the same moment', async () => {
        await put('a.scm', 'one')
        const { documents } = storage
        expect(await documents.create(ADA, 'a.scm', 'first', new Uint8Array([0, 0]))).toBe('first')
        expect(await documents.create(ADA, 'a.scm', 'second', new Uint8Array([0, 0]))).toBe('first')
      })

      test('knows a document by its id to the letter', async () => {
        await put('a.scm', 'one')
        const id = await idOf('a.scm')
        for (const other of [id.toUpperCase(), `${id} `, '\u00e9']) {
          expect(await server.projectOf(other)).toBeUndefined()
        }
      })

      test('tells which project a document is in', async () => {
        await put('a.scm', 'one')
        expect(await server.projectOf(await idOf('a.scm'))).toBe(ADA)
        expect(await server.projectOf('none')).toBeUndefined()
        await expect(
          server.load('none', new Y.Doc(), {
            onStored: vi.fn(), onRenamed: vi.fn(), onFilesChanged: vi.fn(), onAccessChanged: vi.fn(), onEnded: vi.fn(),
          }),
        ).rejects.toThrow(DocumentEnded)
      })
    })

    describe('storing', () => {
      test('saves the text and the document, for a server that starts later', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        file.type('one, two')
        await file.store()
        expect(file.events).toEqual(['stored'])
        expect(await stored('a.scm')).toBe('one, two')

        const page = pageOf(file.document)
        page.type('one, two, three')
        const later = await open('a.scm', new Documents(storage))
        sync(page.document, later.document)
        expect(later.text()).toBe('one, two, three')
        expect(page.text()).toBe('one, two, three')
      })

      test.runIf(isMariaDb)('gives both the same time', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        file.type('two')
        await file.store()
        const [[row]] = await sql.query<RowDataPacket[]>(
          `SELECT updated_at = stored_at AS same, ABS(TIMESTAMPDIFF(MINUTE, stored_at,
             UTC_TIMESTAMP())) AS age FROM documents JOIN files ON files.id = file_id`)
        expect(row).toEqual({ same: 1, age: 0 })
      })

      test('does nothing if nothing has changed', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        const save = vi.spyOn(storage.documents, 'save')
        await file.store()
        file.type('two')
        await file.store()
        await file.store()
        expect(save).toHaveBeenCalledOnce()
      })

      test('leaves what arrives meanwhile for the next time', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        file.type('one, two')
        const save = storage.documents.save.bind(storage.documents)
        vi.spyOn(storage.documents, 'save').mockImplementationOnce(async (...args) => {
          file.type('one, two, three')
          return save(...args)
        })
        await file.store()
        expect(await stored('a.scm')).toBe('one, two')
        await file.store()
        expect(await stored('a.scm')).toBe('one, two, three')
        // The first told of what it had stored, and not of what was typed since.
        expect(file.events).toEqual(['behind', 'stored'])
      })

      test('that fails keeps the edits, and says so', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        file.type('two')
        vi.spyOn(storage.documents, 'save').mockRejectedValueOnce(new Error('away'))
        await expect(file.store()).rejects.toThrow('away')
        expect(file.events).toEqual([])
        await file.store()
        expect(await stored('a.scm')).toBe('two')
      })

      test('does not bring back a file that something else deleted', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        await storage.files.remove(ADA, 'a.scm', new Date())
        file.type('two')
        await file.store()
        expect(file.events).toEqual(['replaced'])
        expect(await stored('a.scm')).toBeUndefined()

        // Nor does it write to one made in its place.
        await put('a.scm', 'new')
        file.type('three')
        await file.store()
        expect(await stored('a.scm')).toBe('new')
      })
    })

    // An older server, or someone at the database.
    describe('a file that something else writes', () => {
      beforeEach(() => { vi.spyOn(console, 'warn').mockReturnValue() })

      test('while it is open, keeps that and every edit', async () => {
        await put('a.scm', '1\n2\n3\n4\n5\n')
        const file = await open('a.scm')
        file.type('1 stored\n2\n3\n4\n5\n')
        await file.store()
        const page = pageOf(file.document)

        await put('a.scm', '1 stored\n2\n3 foreign\n4\n5\n')
        file.type('1 stored\n2\n3\n4\n5 here\n')
        page.type('1 stored\n2 in a browser\n3\n4\n5\n')
        await file.store()

        expect(await stored('a.scm')).toBe('1 stored\n2\n3 foreign\n4\n5 here\n')
        expect(file.text()).toBe(await stored('a.scm'))
        expect(file.events).toEqual(['stored', 'stored'])
        sync(page.document, file.document)
        expect(page.text()).toBe('1 stored\n2 in a browser\n3 foreign\n4\n5 here\n')
        await file.store()
        expect(await stored('a.scm')).toBe(page.text())
      })

      test('is not what a byte order mark in the text makes it', async () => {
        const warned = vi.spyOn(console, 'warn')
        await put('a.scm', 'one')
        const { document, type, store } = await open('a.scm')
        type('\uFEFFone')
        await store()
        document.destroy()
        expect((await open('a.scm', new Documents(storage))).text()).toBe('\uFEFFone')
        expect(warned).not.toHaveBeenCalled()
      })

      test('while nobody has it open, takes it in once', async () => {
        await put('a.scm', 'A')
        const file = await open('a.scm')
        file.type('AX')
        await file.store()
        const page = pageOf(file.document)

        await put('a.scm', 'AXB')
        // The server ends right after loading, twice, before anyone edits.
        for (let i = 0; i < 2; i++) {
          const later = await open('a.scm', new Documents(storage))
          sync(page.document, later.document)
          expect(page.text()).toBe('AXB')
        }
      })

      test('while it is being loaded, takes that in once too', async () => {
        await put('a.scm', 'A\n')
        await idOf('a.scm')
        await put('a.scm', 'A\nB\n')
        const save = storage.documents.save.bind(storage.documents)
        const saving = vi.spyOn(storage.documents, 'save')
        saving.mockImplementationOnce(async (...args) => {
          await put('a.scm', 'A\nB\nC\n')
          return save(...args)
        })
        expect((await open('a.scm')).text()).toBe('A\nB\nC\n')
        expect(await stored('a.scm')).toBe('A\nB\nC\n')

        let writes = 0
        saving.mockImplementation(async (...args) => {
          await put('a.scm', `foreign ${++writes}`)
          return save(...args)
        })
        await put('a.scm', 'foreign')
        await expect(open('a.scm', new Documents(storage)))
          .rejects.toThrow('changed each time')
      })

      test('is not opened if that cannot be stored', async () => {
        await put('a.scm', 'A')
        await idOf('a.scm')
        await put('a.scm', 'AB')
        vi.spyOn(storage.documents, 'save').mockRejectedValueOnce(new Error('away'))
        await expect(open('a.scm')).rejects.toThrow('away')
        expect((await open('a.scm')).text()).toBe('AB')
      })

      test('again and again, is given up on for now', async () => {
        await put('a.scm', '1\n2\n')
        const file = await open('a.scm')
        const save = storage.documents.save.bind(storage.documents)
        let writes = 0
        const saving = vi.spyOn(storage.documents, 'save').mockImplementation(
          async (...args) => {
            await put('a.scm', `1\n2 foreign ${++writes}\n`)
            return save(...args)
          })
        file.type('1 typed\n2\n')
        await expect(file.store()).rejects.toThrow('changed each time')
        saving.mockRestore()
        await file.store()
        expect(await stored('a.scm')).toBe(`1 typed\n2 foreign ${writes}\n`)
        expect(file.text()).toBe(await stored('a.scm'))
      })

      const latin = new Uint8Array([0x63, 0x61, 0x66, 0xe9])

      test('with what is not text, is over while it is open', async () => {
        await put('a.txt', 'one')
        const file = await open('a.txt')
        await put('a.txt', latin)
        file.type('two')
        await file.store()
        expect(file.events).toEqual(['replaced'])
        expect(await storage.files.read(ADA, 'a.txt')).toEqual(latin)
      })

      test('with what is not text, does not open, and does again after that', async () => {
        await put('a.txt', 'one')
        const docId = await idOf('a.txt')
        await put('a.txt', latin)
        const watcher = {
          onStored: vi.fn(), onRenamed: vi.fn(), onFilesChanged: vi.fn(), onAccessChanged: vi.fn(), onEnded: vi.fn(),
        }
        await expect(server.load(docId, new Y.Doc(), watcher)).rejects.toThrow('replaced')
        expect(await storage.files.read(ADA, 'a.txt')).toEqual(latin)
        await put('a.txt', 'two')
        const file = await open('a.txt')
        expect(file.docId).not.toBe(docId)
        expect(file.text()).toBe('two')
      })

      test('and a document that cannot be read any more is made again', async () => {
        vi.spyOn(console, 'error').mockReturnValue()
        await put('a.scm', 'one')
        await storage.documents.create(ADA, 'a.scm', 'damaged', new Uint8Array([9, 9, 9]))
        await expect(open('a.scm')).rejects.toThrow('replaced')
        const file = await open('a.scm')
        expect(file.docId).not.toBe('damaged')
        expect(file.text()).toBe('one')
      })

      test('and a document that would take minutes to load is made again', async () => {
        vi.spyOn(console, 'error').mockReturnValue()
        const [count, slow] = [20_000, new Y.Doc()]
        textIn(slow).insert(0, 'x'.repeat(count + 1))
        const state = Y.mergeUpdates([
          Y.encodeStateAsUpdate(slow), farApart(slow.clientID, count)])
        await put('a.scm', 'one')
        await storage.documents.create(ADA, 'a.scm', 'slow', state)
        await expect(open('a.scm')).rejects.toThrow('replaced')
        expect((await open('a.scm')).text()).toBe('one')
      })
    })

    describe('a document that gets too large', () => {
      /** Types one character more than a document may have parts, each of its own. */
      const overfill = ({ document }: { document: Y.Doc }) => {
        document.transact(() => {
          for (let i = 0; i <= MAX_PARTS; i++) textIn(document).insert(0, i % 60 ? 'x' : '\n')
        }, 'grace')
      }

      test('is stored, and made anew from its text', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        overfill(file)
        const text = file.text()
        await server.store(file.docId)
        expect(file.events).toEqual(['stored', 'replaced'])
        expect(await stored('a.scm')).toBe(text)
        expect(await versions('a.scm')).toEqual([text, 'one'])

        const next = await open('a.scm')
        expect(next.docId).not.toBe(file.docId)
        expect(next.text()).toBe(text)
        expect(Y.encodeStateAsUpdate(next.document).length).toBeLessThan(text.length + 100)
        next.type('two')
        await server.store(next.docId)
        expect(await stored('a.scm')).toBe('two')
      })

      test('so does one with few parts, which are long', async () => {
        await put('a.txt', 'one')
        const file = await open('a.txt')
        textIn(file.document).insert(0, '界'.repeat(2_700_000))
        await server.store(file.docId)
        expect(file.events).toEqual(['stored', 'replaced'])
      })

      test('takes the whole file that made it so', async () => {
        await put('a.scm', 'one')
        const file = await open('a.scm')
        overfill(file)
        const saving = server.write(
          { projectId: ADA, name: 'a.scm' }, bytes('two'), fingerprint(file.text()))
        expect(await saving).toBe(true)
        expect(await stored('a.scm')).toBe('two')
        expect(file.events).toEqual(['stored', 'replaced'])
      })

      test('has no room for more until it is stored', async () => {
        await put('a.txt', 'one')
        const { docId, document } = await open('a.txt')
        expect(server.hasRoomFor(docId, 8_000_000)).toBe(true)
        textIn(document).insert(0, 'x'.repeat(5_000_000))
        expect(server.hasRoomFor(docId, 8_000_000)).toBe(false)
        textIn(document).delete(0, 4_000_000)
        await server.store(docId)
        expect(server.hasRoomFor(docId, 8_000_000)).toBe(true)
      })
    })

    test('a document that is let go of is loaded again as it was stored', async () => {
      await put('a.scm', 'one')
      const broken = await open('a.scm')
      broken.type('two')
      server.letGo(broken.docId)
      await server.store(broken.docId)
      expect(broken.events).toEqual(['replaced'])
      const again = await open('a.scm')
      expect(again.docId).toBe(broken.docId)
      expect(again.text()).toBe('one')
    })

    test.each([true, false])(
      'what it holds after that is not stored either, if it is being stored: %s', async (isSaved) => {
        await put('a.scm', 'one')
        const broken = await open('a.scm')
        broken.type('two', 'grace')
        const save = storage.documents.save.bind(storage.documents)
        vi.spyOn(storage.documents, 'save').mockImplementationOnce((...args) => {
          broken.type('broken', 'grace')
          server.letGo(broken.docId)
          return isSaved ? save(...args) : Promise.resolve(false)
        })
        await server.store(broken.docId, 'forced')
        expect(await stored('a.scm')).toBe(isSaved ? 'two' : 'one')
        expect(await versions('a.scm')).toEqual([])
      })

    describe('a whole file, while it is open', () => {
      const file = { projectId: ADA, name: 'a.scm' }

      test('is read as it is on the pages', async () => {
        await put('a.scm', 'one')
        const { type } = await open('a.scm')
        type('two')
        expect(decode(await server.read(file))).toBe('two')
        expect(await server.read({ projectId: GRACE, name: 'a.scm' })).toBeUndefined()
        expect(await server.read({ projectId: ADA, name: 'none.scm' })).toBeUndefined()
      })

      test('is written as an edit, which is stored once that is answered', async () => {
        await put('a.scm', '1\n2\n3\n')
        const { document, text } = await open('a.scm')
        const page = pageOf(document)
        page.type('1 typed\n2\n3\n')
        expect(await server.write(file, bytes('1\n2\n3 saved\n'))).toBe(true)
        expect(text()).toBe('1\n2\n3 saved\n')
        expect(await stored('a.scm')).toBe(text())
        sync(page.document, document)
        expect(text()).toBe('1 typed\n2\n3 saved\n')
      })

      test('is written only over the text that is expected', async () => {
        await put('a.scm', 'one')
        const { type, text } = await open('a.scm')
        type('two')
        expect(await server.write(file, bytes('three'), fingerprint('one'))).toBe(false)
        expect(text()).toBe('two')
        expect(await server.write(file, bytes('three'), fingerprint('two'))).toBe(true)
        expect(await stored('a.scm')).toBe('three')
      })

      test('may be expected to have the line breaks that it had', async () => {
        await put('a.scm', '1\r\n2\r\n')
        const { type } = await open('a.scm')
        const expected = fingerprint('1\r\n2\r\n')
        expect(await server.write(file, bytes('1\n2\n3\n'), expected)).toBe(true)
        // By now it has others, and so it says something of the text.
        type('typed')
        expect(await server.write(file, bytes('4'), expected)).toBe(false)
      })

      test('is read as it was until it is edited, line breaks and all', async () => {
        await put('a.scm', '1\r\n2\r\n')
        const { docId, document } = await open('a.scm')
        const read = decode(await server.read(file))
        expect(read).toBe('1\r\n2\r\n')
        await server.leave(docId)
        document.destroy()
        expect(await server.write(file, bytes('1\n'), fingerprint(read ?? ''))).toBe(true)
      })

      test('is written with the line breaks that it was saved with', async () => {
        await put('a.scm', '1\r\n')
        await open('a.scm')
        expect(await server.write(file, bytes('1\n'), fingerprint('1\r\n'))).toBe(true)
        expect(await stored('a.scm')).toBe('1\n')
      })

      // Whoever read it could never save it, or doubled what was written.
      test('can be saved by who reads it after something else wrote it', async () => {
        vi.spyOn(console, 'warn').mockReturnValue()
        await put('a.scm', '1\n')
        const { text } = await open('a.scm')
        await put('a.scm', '1\nforeign\n')
        const read = decode(await server.read(file)) ?? ''
        expect(await server.write(file, bytes(`${read}mine\n`), fingerprint(read))).toBe(true)
        for (const line of ['foreign', 'mine']) expect(text().split(line)).toHaveLength(2)
        expect(await stored('a.scm')).toBe(text())
      })

      // It was answered as saved, and was not.
      test('is written even if the last page leaves meanwhile', async () => {
        await put('a.scm', 'one')
        const { docId, document, type } = await open('a.scm')
        const record = storage.history.record.bind(storage.history)
        vi.spyOn(storage.history, 'record').mockImplementationOnce(async (...args) => {
          await server.leave(docId)
          document.destroy()
          return record(...args)
        })
        expect(await server.write(file, bytes('two'))).toBe(true)
        expect(await stored('a.scm')).toBe('two')
        type('three')
        expect(await stored('a.scm')).toBe('two')
      })

      test('is not written over what something else has just put there', async () => {
        vi.spyOn(console, 'warn').mockReturnValue()
        await put('a.scm', 'one')
        const { events } = await open('a.scm')
        const latin = new Uint8Array([0x63, 0xe9])
        await put('a.scm', latin)
        expect(await server.write(file, bytes('two'), fingerprint('one'))).toBe(false)
        expect(events).toEqual(['replaced'])
        expect(await storage.files.read(ADA, 'a.scm')).toEqual(latin)
      })

      test('is written if something else has just deleted it', async () => {
        await put('a.scm', 'one')
        await open('a.scm')
        const { documents } = storage
        const idOf = documents.idOf.bind(documents)
        vi.spyOn(documents, 'idOf').mockImplementationOnce(async (...args) => {
          const id = await idOf(...args)
          await storage.files.remove(ADA, 'a.scm', new Date())
          return id
        })
        expect(await server.write(file, bytes('two'), fingerprint('one'))).toBe(true)
        expect(await stored('a.scm')).toBe('two')
      })

      test('that could not be written can be tried again', async () => {
        await put('a.scm', 'one')
        await open('a.scm')
        vi.spyOn(storage.documents, 'save').mockRejectedValueOnce(new Error('away'))
        const write = () => server.write(file, bytes('two'), fingerprint('one'))
        await expect(write()).rejects.toThrow('away')
        expect(await write()).toBe(true)
        expect(await stored('a.scm')).toBe('two')
      })

      test('is added to the history when it is replaced without knowing', async () => {
        await put('a.scm', 'one')
        const { type } = await open('a.scm')
        type('two')
        await server.write(file, bytes('three'))
        expect(await versions('a.scm')).toContain('two')
        // Nor can anyone take back an edit to what is not text.
        await server.write(file, new Uint8Array([0x63, 0xe9]), fingerprint('three'))
        expect(await versions('a.scm')).toContain('three')
      })

      test('keeps what is typed while its last version is added', async () => {
        await put('a.scm', 'one')
        const { type } = await open('a.scm')
        type('two')
        const record = storage.history.record.bind(storage.history)
        const recording = vi.spyOn(storage.history, 'record')
        recording.mockImplementationOnce((...args) => {
          type('two typed')
          return record(...args)
        })
        await server.write(file, bytes('three'))
        expect(await versions('a.scm')).toContain('two typed')

        // Rather than lose anything, it is not saved.
        let count = 0
        recording.mockImplementation((...args) => {
          type(`typed ${count++}`)
          return record(...args)
        })
        await expect(server.write(file, bytes('four'))).rejects.toThrow('was edited')
      })

      test('is over once it is replaced by what is not text', async () => {
        await put('a.scm', 'one')
        const { type, store, events } = await open('a.scm')
        type('two')
        const latin = new Uint8Array([0x63, 0xe9])
        expect(await server.write(file, latin)).toBe(true)
        expect(events).toEqual(['stored', 'replaced'])
        type('three')
        await store()
        expect(await storage.files.read(ADA, 'a.scm')).toEqual(latin)
        expect(await versions('a.scm')).toEqual(['two', 'one'])
        expect(await server.open(file)).toBe('not-a-document')
      })

      // Each would otherwise take the other for something else that writes the file.
      test('is written during a store, and pinned, one after the other', async () => {
        const warned = vi.spyOn(console, 'warn')
        await put('a.scm', '')
        const { type, store, text } = await open('a.scm')
        for (let round = 0; round < 10; round++) {
          type(`${text()}typed ${round}\n`)
          const storing = store()
          const writing = server.write(file, bytes(`${text()}saved ${round}\n`))
          await Promise.all([storing, writing, store('forced')])
        }
        expect(warned).not.toHaveBeenCalled()
        expect(await stored('a.scm')).toBe(text())
        for (let round = 0; round < 10; round++) {
          expect(text()).toContain(`typed ${round}\nsaved ${round}\n`)
        }
      })

      test('is stored once, however often that is asked for before it begins', async () => {
        await put('a.scm', 'one')
        const { type, store } = await open('a.scm')
        const save = vi.spyOn(storage.documents, 'save')
        const record = vi.spyOn(storage.history, 'record')
        type('two')
        await Promise.all([store(), store('forced'), store(), store()])
        expect(save).toHaveBeenCalledOnce()
        // And what it held before, once.
        expect(record.mock.calls.map(([, , contents]) => contents)).toEqual(['one', 'two'])
        // The first asked for no version so soon, but the second did.
        type('three')
        await Promise.all([store(), store('forced'), store()])
        expect(save).toHaveBeenCalledTimes(2)
        expect(record).toHaveBeenCalledTimes(3)
        expect(await versions('a.scm')).toEqual(['three', 'two', 'one'])
      })

      test('stays open when it is renamed', async () => {
        await put('a.scm', 'one')
        const { type, store, events } = await open('a.scm')
        type('two')
        expect(await server.rename(file, 'labs/b.scm')).toBe(true)
        await store('forced')
        expect(events).toEqual(['stored', 'renamed labs/b.scm'])
        expect(await stored('labs/b.scm')).toBe('two')
        expect(await stored('a.scm')).toBeUndefined()
        expect(await versions('labs/b.scm')).toEqual(['two', 'one'])
        expect(await versions('a.scm')).toEqual([])
      })

      test('is over when another file takes its name', async () => {
        await put('a.scm', 'one')
        await put('b.scm', 'other')
        const { type, store, events } = await open('a.scm')
        const other = await open('b.scm')
        type('two')
        expect(await server.rename({ projectId: ADA, name: 'b.scm' }, 'a.scm')).toBe(true)
        expect(events).toEqual(['stored', 'gone'])
        type('three')
        await store()
        other.type('other, too')
        await other.store()
        expect(await stored('a.scm')).toBe('other, too')
        expect(await versions('a.scm')).toContain('two')
      })

      test('stays open when a rename to its name fails', async () => {
        await put('a.scm', 'one')
        const { events } = await open('a.scm')
        expect(await server.rename({ projectId: ADA, name: 'none.scm' }, 'a.scm')).toBe(false)
        expect(await server.rename(file, 'a.scm')).toBe(false)
        expect(events).toEqual([])
        expect(await stored('a.scm')).toBe('one')
      })

      test('loses nothing when a rename fails', async () => {
        await put('a.scm', 'one')
        await put('b.scm', 'other')
        const [here, there] = [await open('a.scm'), await open('b.scm')]
        here.type('two')
        there.type('other, too')
        vi.spyOn(storage.files, 'rename').mockRejectedValueOnce(new Error('too long'))
        await expect(server.rename(file, 'b.scm')).rejects.toThrow('too long')
        expect([here.events, there.events])
          .toEqual([['stored', 'replaced'], ['stored', 'replaced']])
        expect([await stored('a.scm'), await stored('b.scm')]).toEqual(['two', 'other, too'])
      })

      test('is over when it is deleted, with its last text in the history', async () => {
        await put('a.scm', 'one')
        const { type, store, events } = await open('a.scm')
        type('two')
        expect(await server.remove(file, new Date())).toBe(true)
        expect(events).toEqual(['stored', 'gone'])
        type('three')
        await store()
        expect(await stored('a.scm')).toBeUndefined()
        expect(await versions('a.scm')).toEqual(['two', 'one'])
        expect((await storage.history.index(ADA, 'a.scm')).deletedAt).toBeDefined()
        expect(await server.remove(file, new Date())).toBe(false)
      })

      // MariaDB takes these for the same name.
      test.runIf(isMariaDb)('is found by a name with a space after it', async () => {
        await put('a.scm', 'one')
        const { type } = await open('a.scm')
        type('two')
        expect(decode(await server.read({ projectId: ADA, name: 'a.scm ' }))).toBe('two')
      })
    })

    describe('the history', () => {
      test('gets a version a minute, and one whenever it is asked for', async () => {
        vi.useFakeTimers({ toFake: ['Date'] })
        await put('a.scm', '')
        const file = await open('a.scm')
        for (const text of ['1', '2', '3']) {
          file.type(text)
          await file.store()
        }
        expect(await versions('a.scm')).toEqual(['1'])
        await file.store('forced')
        await file.store('forced')
        expect(await versions('a.scm')).toEqual(['3', '1'])

        vi.setSystemTime(Date.now() + MERGE_WINDOW_MS)
        file.type('4')
        await file.store()
        file.type('5')
        await file.store()
        expect(await versions('a.scm')).toEqual(['4', '3', '1'])
        await server.leave(file.docId)
        expect(await versions('a.scm')).toEqual(['5', '4', '3', '1'])
      })

      describe('names who edited the file since the version before', () => {
        // Who has an account in this database.
        const [one, two] = [`owner of ${ADA}`, `owner of ${GRACE}`]

        beforeEach(() => { vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('edit') })

        /** @returns the text of each version and who edited it, newest first */
        async function authors() {
          const { snapshots } = await storage.history.index(ADA, 'a.scm')
          return Promise.all(snapshots.map(async ({ id, authors }) =>
            [await storage.history.read(ADA, 'a.scm', id), ...authors?.map((a) => a.id) ?? []]))
        }

        test('each once', async () => {
          await put('a.scm', '')
          const { type, store } = await open('a.scm')
          type('a', two)
          type('ab', one)
          type('abc', two)
          await store('forced')
          type('abcd', two)
          await store('forced')
          // By something that is not a page.
          type('abcde')
          await store('forced')
          expect(await authors()).toEqual([['abcde'], ['abcd', two], ['abc', one, two]])
        })

        test('also if they save it as a whole', async () => {
          await put('a.scm', 'a')
          const { docId, type } = await open('a.scm')
          const file = { projectId: ADA, name: 'a.scm' }
          type('ab', one)
          await server.write(file, bytes('abc'), undefined, two)
          // Which changes nothing.
          await server.write(file, bytes('abc'), undefined, one)
          await server.leave(docId)
          expect(await authors()).toEqual([['abc', two], ['ab', one], ['a']])
        })

        test('also if someone else asks for the version', async () => {
          await put('a.scm', '')
          const file = { projectId: ADA, name: 'a.scm' }
          const record = (contents: string, author: string) =>
            server.record(file, contents, new Date(), true, author)
          await record('nobody has it open', two)
          const { type } = await open('a.scm')
          await record('nobody has edited it', two)
          type('a', one)
          await record('a', two)
          type('ab', two)
          // Which the file never held, so it is not by whoever has just typed.
          await record('b', one)
          await record('ab', one)
          expect(await authors()).toEqual([
            ['ab', two], ['b', one], ['a', one],
            // Which it held when it was opened, whatever that version says.
            ['nobody has edited it', two], [''], ['nobody has it open', two],
          ])
        })

        test('also if they saved it while nobody had it open', async () => {
          const file = { projectId: ADA, name: 'a.scm' }
          // Which is not worth a version yet.
          await server.write(file, bytes(''), undefined, one)
          await server.write(file, bytes('a\r\n'), undefined, one)
          await server.write(file, bytes('ab'), undefined, one)
          await server.write(file, bytes('ab'), undefined, two)
          // Not what is no text, or what was not saved.
          await server.write(file, new Uint8Array([0xff]), undefined, two)
          expect(await server.write(file, bytes('b'), 'something else', two)).toBe(false)
          await server.write(file, bytes('ab'), undefined, two)
          const { type, store } = await open('a.scm')
          type('abc', two)
          await store('forced')
          expect(await authors()).toEqual([['abc', two], ['ab', one], ['a\n', one]])
          // Nobody is to be named for it, but it did happen.
          await server.write({ ...file, name: 'b.scm' }, bytes('b'))
          expect(await versions('b.scm')).toEqual(['b'])
        })

        describe('but nobody for what it held before, however that got there:', () => {
          const file = { projectId: ADA, name: 'a.scm' }

          /** Has someone open the file and type, and asks who its text is said to be by. */
          async function typeAfter() {
            const { type, text, store } = await open('a.scm')
            type(`${text()}, honest`, one)
            await store('forced')
            return authors()
          }

          test('by another name, of which there is no history', async () => {
            await server.write({ ...file, name: '.x' }, bytes('planted'), undefined, two)
            await server.rename({ ...file, name: '.x' }, 'a.scm', two)
            expect(await typeAfter()).toEqual([['planted, honest', one], ['planted']])
          })

          test('as a copy', async () => {
            await storage.files.write(GRACE, 'c.scm', bytes('planted'))
            const files = [{ name: 'c.scm', as: 'a.scm', isMoved: false }]
            await server.addFiles(ADA, { from: GRACE, files }, two)
            expect(await typeAfter()).toEqual([['planted, honest', one], ['planted']])
          })

          test('before its document was let go of, or could not be renamed', async () => {
            await server.write(file, bytes('older'), undefined, one)
            const { docId, type, store } = await open('a.scm')
            type('older, planted', two)
            await store()
            server.letGo(docId)
            expect(await typeAfter()).toEqual(
              [['older, planted, honest', one], ['older, planted'], ['older', one]])

            const again = await open('a.scm')
            again.type('planted again', two)
            await again.store()
            vi.spyOn(storage.files, 'rename').mockRejectedValueOnce(new Error('too long'))
            await expect(server.rename(file, 'b.scm', two)).rejects.toThrow('too long')
            // Who did that is known, since it was kept before.
            expect((await typeAfter()).slice(0, 2)).toEqual(
              [['planted again, honest', one], ['planted again', two]])
          })

          test('in place of another file, which has a history', async () => {
            await storage.files.write(ADA, 'b.scm', bytes('planted'))
            const { docId, type, store } = await open('b.scm')
            await server.write(file, bytes('one'), undefined, one)
            // Which it does not replace, as `b.scm` has none.
            await server.rename({ ...file, name: 'b.scm' }, 'a.scm', two)
            type('planted, honest', one)
            await store('forced')
            expect(await authors()).toEqual(
              [['planted, honest', one], ['planted'], ['one', one]])
            await server.leave(docId)
          })

          test('also if it was asked to be kept while the file had a hidden name', async () => {
            await storage.files.write(ADA, 'a.scm', bytes('planted'))
            const { type, store } = await open('a.scm')
            await server.rename(file, '.x', two)
            await server.record({ ...file, name: '.x' }, 'planted', new Date(), true, two)
            await server.rename({ ...file, name: '.x' }, 'a.scm', two)
            type('planted, honest', one)
            await store('forced')
            expect(await authors()).toEqual([['planted, honest', one], ['planted']])
          })

          test('nor is whoever types while it is added', async () => {
            await storage.files.write(ADA, 'a.scm', bytes('planted'))
            const { type, store } = await open('a.scm')
            type('planted, honest', one)
            const { history } = storage
            const record = history.record.bind(history)
            vi.spyOn(history, 'record').mockImplementationOnce((...args) => {
              type('planted, honest?', two)
              return record(...args)
            })
            await store('forced')
            await store('forced')
            expect(await authors()).toEqual(
              [['planted, honest?', two], ['planted, honest', one], ['planted']])
          })

          test('nor for having emptied it, but not if it is new', async () => {
            await server.write({ ...file, name: '.x' }, bytes(''), undefined, two)
            await server.rename({ ...file, name: '.x' }, 'a.scm', two)
            const { type, store } = await open('a.scm')
            type('new', one)
            await store('forced')
            expect(await authors()).toEqual([['new', one]])
            await storage.files.write(ADA, 'a.scm', bytes(''))
            server.letGo((await open('a.scm')).docId)
            expect(await typeAfter()).toEqual([[', honest', one], [''], ['new', one]])
          })

          test('also if that could not be added at first', async () => {
            await storage.files.write(ADA, 'a.scm', bytes('planted'))
            const { type, store } = await open('a.scm')
            type('planted, honest', one)
            vi.spyOn(storage.history, 'record').mockRejectedValueOnce(new Error('locked'))
            await expect(store('forced')).rejects.toThrow('locked')
            await store('forced')
            expect(await authors()).toEqual([['planted, honest', one], ['planted']])
          })
        })

        test('and a text once, whatever its line breaks are', async () => {
          const file = { projectId: ADA, name: 'a.scm' }
          await server.write(file, bytes('a\r\nb'), undefined, two)
          await server.record(file, 'a\r\nb', new Date(), true, one)
          expect(await authors()).toEqual([['a\nb', two]])
        })

        test('and who emptied it', async () => {
          const file = { projectId: ADA, name: 'a.scm' }
          await server.write(file, bytes('a'), undefined, one)
          await server.write(file, bytes(''), undefined, two)
          expect(await authors()).toEqual([['', two], ['a', one]])
        })

        test('and in the next one, who typed while it was added', async () => {
          await put('a.scm', '')
          const { type, store } = await open('a.scm')
          type('a', one)
          const record = storage.history.record.bind(storage.history)
          vi.spyOn(storage.history, 'record').mockImplementationOnce((...args) => {
            type('ab', two)
            return record(...args)
          })
          await store('forced')
          await store('forced')
          expect(await authors()).toEqual([['ab', two], ['a', one]])
        })

        test('also if it could not be added at first', async () => {
          await put('a.scm', '')
          const { type, store } = await open('a.scm')
          type('a', one)
          vi.spyOn(storage.history, 'record').mockRejectedValueOnce(new Error('locked'))
          await expect(store('forced')).rejects.toThrow('locked')
          type('ab', two)
          await store('forced')
          expect(await authors()).toEqual([['ab', one, two]])
        })

        test('but not who took it all back', async () => {
          await put('a.scm', '')
          const { type, store } = await open('a.scm')
          type('a', one)
          await store('forced')
          type('ab', two)
          type('a', two)
          await store('forced')
          type('abc', one)
          await store('forced')
          expect(await authors()).toEqual([['abc', one], ['a', one]])
        })
      })

      test('does not get in the way of storing, unless it was asked for', async () => {
        const logged = vi.spyOn(console, 'error').mockReturnValue()
        await put('a.scm', 'one')
        const file = await open('a.scm')
        vi.spyOn(storage.history, 'record').mockRejectedValue(new Error('locked'))
        file.type('two')
        await file.store()
        expect(await stored('a.scm')).toBe('two')
        expect(logged).toHaveBeenCalled()
        await expect(file.store('forced')).rejects.toThrow('locked')
        // Or its text would be nowhere.
        await expect(server.remove({ projectId: ADA, name: 'a.scm' }, new Date()))
          .rejects.toThrow('locked')
        expect(await stored('a.scm')).toBe('two')
      })

      test('does not get in the way of saving a file that nobody has open', async () => {
        const logged = vi.spyOn(console, 'error').mockReturnValue()
        vi.spyOn(storage.history, 'record').mockRejectedValue(new Error('locked'))
        expect(await server.write({ projectId: ADA, name: 'a.scm' }, bytes('one'))).toBe(true)
        expect(await stored('a.scm')).toBe('one')
        expect(logged).toHaveBeenCalledOnce()
      })

      test('knows whether it has a text, to the letter', async () => {
        await storage.history.record(ADA, 'a.scm', 'One', new Date(), true)
        await storage.history.record(ADA, 'a.scm', 'two', new Date(), true)
        expect(await storage.history.has(ADA, 'a.scm', 'One')).toBe(true)
        for (const [projectId, name, text] of [
          [ADA, 'a.scm', 'one'], [ADA, 'b.scm', 'One'], [GRACE, 'a.scm', 'One'],
        ]) {
          expect(await storage.history.has(projectId, name, text)).toBe(false)
        }
      })
    })

    describe('moving a file to another project', () => {
      const move = { name: 'labs/a.scm', as: 'a.scm', isMoved: true }
      const copy = { name: 'labs/b.scm', as: 'b.scm', isMoved: false }
      const inGrace = async (name: string) => decode(await storage.files.read(GRACE, name))

      test('takes along what was just typed, its history and its document', async () => {
        await put('labs/a.scm', 'one')
        await put('labs/b.scm', 'helper')
        await storage.history.record(ADA, 'labs/a.scm', 'first', new Date(), true)
        await storage.history.record(ADA, 'labs/b.scm', 'helper', new Date(), true)
        // Nobody else's history of that name comes along.
        await storage.history.record(GRACE, 'labs/a.scm', 'hers', new Date(), true)
        const [file, helper] = [await open('labs/a.scm'), await open('labs/b.scm')]
        file.type('typed just now')
        helper.type('also typed')

        expect(await server.addFiles(GRACE, { from: ADA, files: [move, copy] })).toBeUndefined()
        expect(await inGrace('a.scm')).toBe('typed just now')
        expect(await inGrace('b.scm')).toBe('also typed')
        expect(await stored('labs/a.scm')).toBeUndefined()
        expect(await stored('labs/b.scm')).toBe('also typed')
        expect(await storage.history.index(ADA, 'labs/a.scm')).toEqual({ snapshots: [] })
        expect(await storage.history.has(GRACE, 'a.scm', 'first')).toBe(true)
        // Also what was there as it moved, as when the last page closes it.
        expect(await storage.history.has(GRACE, 'a.scm', 'typed just now')).toBe(true)
        expect(await storage.history.has(GRACE, 'labs/a.scm', 'hers')).toBe(true)
        expect(await storage.history.index(GRACE, 'b.scm')).toEqual({ snapshots: [] })

        // The pages that had it open let go of it, and can open it there.
        expect(file.events.at(-1)).toBe(`moved:${GRACE}`)
        expect(await server.projectOf(file.docId)).toBe(GRACE)
        expect(helper.events).toEqual(['stored'])
        file.type('typed too late')
        await server.store(file.docId)
        expect(await inGrace('a.scm')).toBe('typed just now')
      })

      test('does all of it or nothing', async () => {
        await put('labs/a.scm', 'one')
        const file = await open('labs/a.scm')
        expect(await server.addFiles(GRACE, { from: ADA, files: [move, copy] }))
          .toEqual({ missing: 'labs/b.scm' })
        await put('labs/b.scm', 'helper')
        await storage.files.write(GRACE, 'b.scm', bytes('another'))
        expect(await server.addFiles(GRACE, { from: ADA, files: [move, copy] }))
          .toEqual({ taken: 'b.scm' })

        expect(await stored('labs/a.scm')).toBe('one')
        expect(await inGrace('a.scm')).toBeUndefined()
        expect(await inGrace('b.scm')).toBe('another')
        file.type('two')
        await file.store()
        expect(file.events).toEqual(['stored'])
        expect(await stored('labs/a.scm')).toBe('two')
      })

      test('does not replace the history of a file that was deleted', async () => {
        await put('labs/a.scm', 'one')
        await storage.history.record(ADA, 'labs/a.scm', 'one', new Date(), true)
        await storage.history.record(GRACE, 'a.scm', 'before', new Date(), true)
        expect(await server.addFiles(GRACE, { from: ADA, files: [move] }))
          .toEqual({ taken: 'a.scm' })
        expect(await stored('labs/a.scm')).toBe('one')
      })

      test('as another goes the other way', async () => {
        await put('labs/a.scm', 'one')
        await storage.files.write(GRACE, 'c.scm', bytes('three'))
        const back = { name: 'c.scm', as: 'c.scm', isMoved: true }
        await Promise.all([
          server.addFiles(GRACE, { from: ADA, files: [move] }),
          server.addFiles(ADA, { from: GRACE, files: [back] }),
        ])
        expect([await inGrace('a.scm'), await stored('c.scm')]).toEqual(['one', 'three'])
      })

      test('does not load it under the project that it was in', async () => {
        await put('labs/a.scm', 'one')
        const docId = await idOf('labs/a.scm')
        // The page asks just before, and its turn comes just after.
        vi.spyOn(storage.documents, 'projectOf').mockResolvedValueOnce(ADA)
        await server.addFiles(GRACE, { from: ADA, files: [move] })
        await expect(server.load(docId, new Y.Doc(), {
          onStored: vi.fn(), onRenamed: vi.fn(), onFilesChanged: vi.fn(), onAccessChanged: vi.fn(), onEnded: vi.fn(),
        })).rejects.toMatchObject({ why: `moved:${GRACE}` })
      })
    })

    test.each([
      ['moved', () => server.addFiles(
        GRACE, { from: ADA, files: [{ name: 'a.scm', as: 'a.scm', isMoved: true }] })],
      ['renamed', () => server.rename({ projectId: ADA, name: 'a.scm' }, 'b.scm')],
    ])('pages ask again if nobody knows whether their file was %s', async (_, change) => {
      await put('a.scm', 'one')
      const file = await open('a.scm')
      const lost = new Error('The answer was lost')
      const { projects, files } = storage
      const [addFiles, rename] = [projects.addFiles.bind(projects), files.rename.bind(files)]
      vi.spyOn(projects, 'addFiles')
        .mockImplementation((...args) => addFiles(...args).then(() => { throw lost }))
      vi.spyOn(files, 'rename')
        .mockImplementation((...args) => rename(...args).then(() => { throw lost }))
      await expect(change()).rejects.toThrow('lost')
      expect(file.events).toEqual(['replaced'])
    })

    test.each([
      ['the project that files leave', ADA], ['the one that they go to', GRACE],
    ])('moving files waits for a save in %s', async (_, busy) => {
      await put('a.scm', 'one')
      const move = vi.spyOn(storage.projects, 'addFiles')
      const finish = saveSlowly(busy)
      const moved = server.addFiles(
        GRACE, { from: ADA, files: [{ name: 'a.scm', as: 'a.scm', isMoved: true }] })
      await aWhile()
      expect(move).not.toHaveBeenCalled()
      finish()
      expect(await moved).toBeUndefined()
    })

    // Which one may only view, so that would stop those who edit it (#986).
    test('copying files does not wait for a save in the project that they are from', async () => {
      await put('a.scm', 'one')
      const { type } = await open('a.scm')
      const finish = saveSlowly(ADA)
      const copy = (as: string) =>
        server.addFiles(GRACE, { from: ADA, files: [{ name: 'a.scm', as, isMoved: false }] })
      expect(await copy('a.scm')).toBeUndefined()
      // But for what was just typed, which no other way leads to.
      type('two')
      const copied = copy('b.scm')
      finish()
      expect(await copied).toBeUndefined()
      expect(decode(await storage.files.read(GRACE, 'b.scm'))).toBe('two')
    })

    test('nor does saving wait for those who copy', async () => {
      await put('a.scm', 'one')
      vi.spyOn(storage.projects, 'create').mockReturnValue(new Promise(() => { /* never */ }))
      vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('view')
      const files = { from: ADA, files: [{ name: 'a.scm', as: 'a.scm', isMoved: false }] }
      void server.createProject({ ownerId: 'grace', name: 'Copy' }, files)
      await aWhile()
      expect(await server.write({ projectId: ADA, name: 'a.scm' }, bytes('two'))).toBe(true)
    })

    test('each person copies one thing at a time', async () => {
      const create = vi.spyOn(storage.projects, 'create')
        .mockReturnValueOnce(new Promise(() => { /* never */ }))
      vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('view')
      const copy = (ownerId: string) =>
        server.createProject({ ownerId, name: 'Copy' }, { from: ADA, files: [] })
      void copy(`owner of ${ADA}`)
      void copy(`owner of ${ADA}`)
      await aWhile()
      expect(create).toHaveBeenCalledTimes(1)
      void copy(`owner of ${GRACE}`)
      await aWhile()
      expect(create).toHaveBeenCalledTimes(2)
    })

    // The API has asked before, but a turn can take a while to come (#993).
    describe.each([
      ['is removed', undefined, ProjectGone], ['may only view the project', 'view', OnlyToView],
    ] as const)('whoever %s while they wait for their turn', (_, role, error) => {
      const file = { projectId: ADA, name: 'a.scm' }
      const files = { from: GRACE, files: [{ name: 'c.scm', as: 'c.scm', isMoved: false }] }

      test.each([
        ['save', () => server.write(file, bytes('two'), undefined, 'ben')],
        ['add a version', () => server.record(file, 'two', new Date(), true, 'ben')],
        ['rename', () => server.rename(file, 'b.scm', 'ben')],
        ['delete', () => server.remove(file, new Date(), 'ben')],
        ['add files', () => server.addFiles(ADA, files, 'ben')],
      ])('does not %s', async (_, change) => {
        await put('a.scm', 'one')
        await storage.files.write(GRACE, 'c.scm', bytes('three'))
        const roleOf = vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('edit')
        const finish = saveSlowly(ADA)
        const changed = change()
        await aWhile()
        roleOf.mockImplementation((_, projectId) =>
          Promise.resolve(projectId === ADA ? role : 'owner'))
        finish()
        await expect(changed).rejects.toThrow(error)
        expect((await storage.files.list(ADA)).map(({ name }) => name)).toEqual(['a.scm'])
        expect(await stored('a.scm')).toBe('one')
        expect(await versions('a.scm')).toEqual([])
      })
    })

    test('nobody copies from a project that they are removed from, but from a lab', async () => {
      const roleOf = vi.spyOn(storage.projects, 'roleOf').mockResolvedValue(undefined)
      const create = vi.spyOn(storage.projects, 'create').mockResolvedValue(undefined)
      const project = { ownerId: 'ben', name: 'Copy' }
      const files = { from: ADA, files: [] }
      await expect(server.createProject(project, files)).rejects.toThrow(ProjectGone)
      await expect(server.addFiles(GRACE, files, 'ben')).rejects.toThrow(ProjectGone)
      expect(create).not.toHaveBeenCalled()
      expect(roleOf.mock.calls).toEqual([['ben', ADA], ['ben', ADA]])
      expect(await server.createProject({ ...project, labId: 'lab' }, files))
        .toHaveProperty('id')
    })

    // As when that person's account is deleted, and someone else has the project then.
    test('nobody deletes a project that went on to someone else while they waited', async () => {
      const remove = vi.spyOn(storage.projects, 'remove')
      const roleOf = vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('owner')
      const finish = saveSlowly(ADA)
      const removed = server.removeProject(ADA, 'ada')
      await aWhile()
      roleOf.mockImplementation((id) => Promise.resolve(id === 'ada' ? undefined : 'owner'))
      finish()
      await expect(removed).rejects.toThrow(ProjectGone)
      expect(remove).not.toHaveBeenCalled()
    })

    // Whoever asks, a student who starts from a lab included.
    test('what is too much to copy at once is refused, and what is just not is copied', async () => {
      vi.spyOn(storage.projects, 'create').mockResolvedValue(undefined)
      const size = vi.spyOn(storage.files, 'sizeOf').mockResolvedValue(100_000_000)
      const copy = (count: number, isMoved = false) => server.createProject(
        { ownerId: 'ada', name: 'Copy', labId: 'lab' },
        { from: ADA, files: Array.from({ length: count }, (_, i) => i.toString())
          .map((name) => ({ name, as: name, isMoved })) })
      expect(await copy(1000)).toHaveProperty('id')
      await expect(copy(1001)).rejects.toThrow('At most 1,000 files')
      size.mockResolvedValue(100_000_001)
      await expect(copy(1)).rejects.toThrow(TooMuch)
    })

    test('the size of files is that of all their contents', async () => {
      await storage.files.write(ADA, 'a.scm', bytes('one'))
      await storage.files.write(ADA, 'b.scm', bytes('é'))
      await storage.files.write(ADA, 'c.scm', bytes('three'))
      expect(await storage.files.sizeOf(ADA, ['a.scm', 'b.scm', 'none.scm'])).toBe(5)
      expect(await storage.files.sizeOf(ADA, ['none.scm'])).toBe(0)
      expect(await storage.files.sizeOf(ADA, [])).toBe(0)
    })

    // ---------- how much an account can hold (#989) ----------

    const OWNER = isMariaDb ? `owner of ${ADA}` : 'ada'

    /** Has every account hold so many bytes, and own so many projects. */
    const holding = (bytes: number, projects = 1) =>
      vi.spyOn(storage.projects, 'usageOf').mockResolvedValue({ bytes, projects })

    const copyOf = (name: string, isMoved = false) =>
      ({ from: ADA, files: [{ name, as: `new ${name}`, isMoved }] })

    test('an account holds its files, their versions and what they are edited through', async () => {
      const before = await storage.projects.usageOf(OWNER)
      const added = async () => (await storage.projects.usageOf(OWNER)).bytes - before.bytes
      const others = await storage.projects.usageOf(isMariaDb ? `owner of ${GRACE}` : 'grace')

      const large = 'λ'.repeat(5000)
      await storage.files.write(ADA, 'large.scm', bytes(large))
      expect(await added()).toBe(10_000)
      // However small it is.
      await storage.files.write(ADA, 'empty.scm', bytes(''))
      expect(await added()).toBe(10_000 + MIN_BYTES)
      await storage.history.record(ADA, 'large.scm', large, new Date(), true)
      await storage.history.record(ADA, 'large.scm', 'small', new Date(), true)
      expect(await added()).toBe(20_000 + 2 * MIN_BYTES)
      await storage.documents.create(ADA, 'large.scm', 'doc', new Uint8Array(7000))
      expect(await added()).toBe(27_000 + 2 * MIN_BYTES)
      // Its versions stay with a file that is deleted.
      await storage.files.remove(ADA, 'large.scm', new Date())
      expect(await added()).toBe(10_000 + 2 * MIN_BYTES)

      expect(before.projects).toBe((await storage.projects.usageOf(OWNER)).projects)
      expect(await storage.projects.usageOf(isMariaDb ? `owner of ${GRACE}` : 'grace'))
        .toEqual(others)
      expect(await storage.projects.usageOf('nobody')).toEqual({ projects: 0, bytes: 0 })
    })

    test('a file is saved for as long as there is room for it', async () => {
      const save = (name: string) =>
        server.write({ projectId: ADA, name }, bytes('four'), undefined, undefined)
      holding(MAX_ACCOUNT_BYTES - 4)
      expect(await save('a.scm')).toBe(true)
      holding(MAX_ACCOUNT_BYTES - 3)
      await expect(save('a.scm')).rejects.toThrow('there is no room')
      await expect(save('b.scm')).rejects.toThrow(TooMuch)
      expect(await stored('b.scm')).toBeUndefined()
      expect(await versions('a.scm')).toEqual(['four'])
    })

    test('one that is no text can become smaller without room', async () => {
      const save = (name: string, size: number) =>
        server.write({ projectId: ADA, name }, new Uint8Array(size), undefined, undefined)
      await put('a.png', new Uint8Array(100))
      await put('a.scm', 'x'.repeat(100))
      holding(MAX_ACCOUNT_BYTES + 1)
      expect(await save('a.png', 100)).toBe(true)
      expect(await save('a.png', 50)).toBe(true)
      await expect(save('a.png', 51)).rejects.toThrow(TooMuch)
      expect(await stored('a.png')).toHaveLength(50)
      // Of text, there would also be a version.
      await expect(save('a.scm', 50)).rejects.toThrow(TooMuch)
      holding(MAX_ACCOUNT_BYTES - 10)
      expect(await save('a.png', 60)).toBe(true)
      await expect(save('a.png', 71)).rejects.toThrow(TooMuch)
    })

    test('what an account holds is added up once for all who ask at a time', async () => {
      const asked = holding(0).mockImplementation(async () => {
        await new Promise((resolve) => setTimeout(resolve, 200))
        return { bytes: MAX_ACCOUNT_BYTES + 1, projects: 1 }
      })
      const answers = await Promise.all(Array.from({ length: 20 }, () => server.isFull(ADA)))
      expect(answers).toEqual(Array(20).fill(true))
      expect(asked).toHaveBeenCalledTimes(1)
      // Nor is an answer from before taken for the present, or a failure.
      asked.mockRejectedValueOnce(new Error('The database is gone'))
      await expect(server.isFull(ADA)).rejects.toThrow('gone')
      holding(0)
      expect(await server.isFull(ADA)).toBe(false)
    })

    test('the history of a deleted file can be deleted too, by its owner', async () => {
      const file = { projectId: ADA, name: 'a.scm' }
      const role = vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('owner')
      await server.write(file, bytes('one'), undefined, undefined)
      expect(await server.forget(file, 'ada')).toBe(false)
      expect(await versions('a.scm')).toEqual(['one'])
      await server.remove(file, new Date())
      role.mockResolvedValue('edit')
      await expect(server.forget(file, 'grace')).rejects.toThrow(ProjectGone)
      expect(await versions('a.scm')).toEqual(['one'])
      role.mockResolvedValue('owner')
      const before = await storage.projects.usageOf(OWNER)
      expect(await server.forget(file, 'ada')).toBe(true)
      expect(await versions('a.scm')).toEqual([])
      expect((await storage.projects.usageOf(OWNER)).bytes).toBe(before.bytes - MIN_BYTES)
    })

    test('nor is a version added without room, or one that no file could have', async () => {
      await put('a.scm', 'one')
      const record = (contents: string) => server.record(
        { projectId: ADA, name: 'a.scm' }, contents, new Date(), true, 'ada')
      vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('owner')
      await expect(record('x'.repeat(2_000_001))).rejects.toThrow('too long')
      expect((await record('two')).recorded).toBe(true)
      holding(MAX_ACCOUNT_BYTES)
      await expect(record('three')).rejects.toThrow(TooMuch)
      expect(await versions('a.scm')).toEqual(['two'])
    })

    test('a full account can still be read and tidied up', async () => {
      await put('a.scm', 'one')
      await put('b.scm', 'two')
      const project = { ownerId: OWNER, name: 'Lab' }
      holding(MAX_ACCOUNT_BYTES + 1)
      const file = { projectId: ADA, name: 'a.scm' }
      expect(decode(await server.read(file))).toBe('one')
      expect(await server.isFull(ADA)).toBe(true)
      expect(await server.isFull('gone')).toBe(false)
      expect(await server.rename(file, 'c.scm')).toBe(true)
      expect(await server.remove({ projectId: ADA, name: 'c.scm' }, new Date())).toBe(true)
      // Out of a project that cannot be deleted, into one that can.
      vi.spyOn(storage.projects, 'roleOf').mockResolvedValue('owner')
      const made = await server.createProject(project, copyOf('b.scm', true))
      if (!('id' in made)) throw new Error('It was not made')
      expect(await stored('b.scm')).toBeUndefined()
      const back = { from: made.id, files: [{ name: 'new b.scm', as: 'b.scm', isMoved: true }] }
      expect(await server.addFiles(ADA, back)).toBeUndefined()
      expect(await stored('b.scm')).toBe('two')

      // But nothing is added to it.
      await expect(server.createProject(project, copyOf('b.scm'))).rejects.toThrow(TooMuch)
      await expect(server.addFiles(ADA, copyOf('b.scm'))).rejects.toThrow(TooMuch)
      await expect(server.addFiles(GRACE, copyOf('b.scm', true))).rejects.toThrow(TooMuch)
      expect(await server.removeProject(made.id)).toBe(true)
    })

    test('a copy counts with all that it has', async () => {
      await put('a.scm', 'x'.repeat(10_000))
      holding(MAX_ACCOUNT_BYTES - 9_000)
      await expect(server.addFiles(ADA, copyOf('a.scm'))).rejects.toThrow(TooMuch)
      holding(MAX_ACCOUNT_BYTES - 20_000)
      expect(await server.addFiles(ADA, copyOf('a.scm'))).toBeUndefined()

      // However small they are.
      const files = ['b.scm', 'c.scm', 'd.scm'].map((name) => ({ name, as: `new ${name}`, isMoved: false }))
      for (const { name } of files) await put(name, '')
      holding(MAX_ACCOUNT_BYTES - 3 * MIN_BYTES + 1)
      await expect(server.addFiles(ADA, { from: ADA, files })).rejects.toThrow(TooMuch)
      holding(MAX_ACCOUNT_BYTES - 3 * MIN_BYTES)
      expect(await server.addFiles(ADA, { from: ADA, files })).toBeUndefined()
    })

    test('what is typed until an account is full is stored, with a version', async () => {
      await put('a.scm', 'one')
      const page = await open('a.scm')
      page.type('one two')
      holding(MAX_ACCOUNT_BYTES)
      await server.store(page.docId, 'none')
      expect(page.events).toEqual(['stored'])

      page.type('one two three')
      holding(MAX_ACCOUNT_BYTES + 1)
      await server.store(page.docId, 'none')
      expect(page.events).toEqual(['stored', 'stored', 'replaced'])
      expect(await stored('a.scm')).toBe('one two three')
      expect((await versions('a.scm'))[0]).toBe('one two three')
    })

    test('a document that is let go of as that is asked is nobody’s text', async () => {
      await put('a.scm', 'one')
      const page = await open('a.scm')
      holding(MAX_ACCOUNT_BYTES + 1).mockImplementation(() => {
        page.document.destroy()
        return Promise.resolve({ bytes: MAX_ACCOUNT_BYTES + 1, projects: 1 })
      })
      page.type('one two')
      await server.store(page.docId, 'none')
      expect(await stored('a.scm')).toBe('one two')
      expect(page.events).toEqual(['stored'])
      expect(await versions('a.scm')).toEqual([])
    })

    test('nobody owns more than 500 projects', async () => {
      const project = { ownerId: OWNER, name: 'Lab' }
      holding(0, MAX_PROJECTS)
      await expect(server.createProject(project)).rejects.toThrow('at most 500 projects')
      holding(0, MAX_PROJECTS - 1)
      const made = await server.createProject(project)
      expect(made).toHaveProperty('id')
      if ('id' in made) await server.removeProject(made.id)
    })

    test('no project has more than 1,000 files', async () => {
      await put('a.scm', 'one')
      const names = vi.spyOn(storage.files, 'names')
      const full = Array.from({ length: MAX_FILES }, (_, i) => i.toString())
      names.mockResolvedValue(full)
      const save = (name: string) => server.write({ projectId: ADA, name }, bytes('two'))
      await expect(save('b.scm')).rejects.toThrow('at most 1,000 files')
      await expect(server.addFiles(ADA, copyOf('a.scm'))).rejects.toThrow('at most 1,000 files')
      expect(await save('a.scm')).toBe(true)
      names.mockResolvedValue(full.slice(1))
      expect(await save('b.scm')).toBe(true)
    })

    test('the names of files are in the order of the list', async () => {
      for (const name of ['b.scm', 'a.scm', 'folder/c.scm']) await put(name, 'one')
      expect(await storage.files.names(ADA)).toEqual(['a.scm', 'b.scm', 'folder/c.scm'])
      expect(await storage.files.names('gone')).toEqual([])
    })

    test('deleting a project waits for a save in it', async () => {
      const remove = vi.spyOn(storage.projects, 'remove').mockResolvedValue(true)
      const finish = saveSlowly(ADA)
      const removed = server.removeProject(ADA)
      await aWhile()
      expect(remove).not.toHaveBeenCalled()
      finish()
      expect(await removed).toBe(true)
    })

    const aWhile = () => new Promise((resolve) => setTimeout(resolve, 20))

    /** Starts to save a file, which goes on until what this returns is called. */
    function saveSlowly(projectId: string): () => void {
      let finish = () => { /* replaced below */ }
      // Also if that is before the save has got as far as this.
      const finished = new Promise<boolean>((resolve) => { finish = () => { resolve(true) } })
      vi.spyOn(storage.files, 'write').mockReturnValueOnce(finished)
      void server.write({ projectId, name: 'slow.scm' }, bytes('one'))
      return finish
    }

    test('a document ends if its project was deleted by something else', async () => {
      const project = { id: 'gone', ownerId: isMariaDb ? `owner of ${ADA}` : 'ada', name: 'Lab' }
      await storage.projects.create(project)
      const file = { projectId: 'gone', name: 'a.scm' }
      await server.write(file, bytes('one'))
      const { docId } = (await server.open(file)) as { docId: string }
      const document = new Y.Doc()
      const onEnded = vi.fn()
      await server.load(docId, document, {
        onStored: vi.fn(), onRenamed: vi.fn(), onFilesChanged: vi.fn(),
        onAccessChanged: vi.fn(), onEnded,
      })
      editTo(textIn(document), 'two')
      await server.store(docId)
      await storage.projects.remove('gone')
      // Or the server would try for ever to add a version.
      await server.leave(docId)
      expect(onEnded).toHaveBeenCalledExactlyOnceWith('replaced')
      await expect(server.write(file, bytes('three'))).rejects.toThrow(ProjectGone)
    })

    test('a save does not work if the project is deleted before it is done', async () => {
      const project = { id: 'going', ownerId: isMariaDb ? `owner of ${ADA}` : 'ada', name: 'Lab' }
      await storage.projects.create(project)
      const file = { projectId: 'going', name: 'a.scm' }
      await server.write(file, bytes('one'))
      const { docId } = (await server.open(file)) as { docId: string }
      await server.load(docId, new Y.Doc(), {
        onStored: vi.fn(), onRenamed: vi.fn(), onFilesChanged: vi.fn(),
        onAccessChanged: vi.fn(), onEnded: vi.fn(),
      })
      // After the text is stored, and before its version is.
      const record = storage.history.record.bind(storage.history)
      vi.spyOn(storage.history, 'record').mockImplementationOnce(async (...args) => {
        await storage.projects.remove('going')
        return record(...args)
      })
      await expect(server.write(file, bytes('two'), fingerprint('one'))).rejects.toThrow(ProjectGone)
    })

    test('a project ends for those who have a file of it open', async () => {
      await put('a.scm', 'one')
      await storage.files.write(GRACE, 'a.scm', bytes('other'))
      const file = await open('a.scm')
      const remove = vi.spyOn(storage.projects, 'remove').mockResolvedValue(false)
      expect(await server.removeProject(ADA)).toBe(false)
      expect(file.events).toEqual([])
      remove.mockResolvedValue(true)
      expect(await server.removeProject(GRACE)).toBe(true)
      expect(file.events).toEqual([])
      expect(await server.removeProject(ADA)).toBe(true)
      expect(file.events).toEqual(['gone'])
    })

    test('pages are told when there are other files in the project', async () => {
      await put('open.scm', 'one')
      const { onFilesChanged } = await open('open.scm')
      const inAda = (name: string) => ({ projectId: ADA, name })
      const changes: [string, number, () => Promise<unknown>][] = [
        ['made', 1, () => server.write(inAda('a.scm'), bytes('one'))],
        ['saved', 0, () => server.write(inAda('a.scm'), bytes('two'))],
        ['refused', 0, () => server.write(inAda('a.scm'), bytes('x'), fingerprint('one'))],
        ['renamed', 1, () => server.rename(inAda('a.scm'), 'b.scm')],
        ['renamed itself', 1, () => server.rename(inAda('open.scm'), 'c.scm')],
        ['copied away', 0, () => server.addFiles(
          GRACE, { from: ADA, files: [{ name: 'b.scm', as: 'b.scm', isMoved: false }] })],
        ['copied here', 1, () => server.addFiles(
          ADA, { from: GRACE, files: [{ name: 'b.scm', as: 'd.scm', isMoved: false }] })],
        ['moved away', 1, () => server.addFiles(
          GRACE, { from: ADA, files: [{ name: 'd.scm', as: 'd.scm', isMoved: true }] })],
        ['deleted', 1, () => server.remove(inAda('b.scm'), new Date())],
        ['not there', 0, () => server.remove(inAda('b.scm'), new Date())],
        ['made elsewhere', 0, () =>
          server.write({ projectId: GRACE, name: 'e.scm' }, bytes('one'))],
      ]
      for (const [what, times, change] of changes) {
        onFilesChanged.mockClear()
        await change()
        expect(onFilesChanged, what).toHaveBeenCalledTimes(times)
      }
    })

    test('a document is let go of when it is destroyed', async () => {
      await put('a.scm', 'one')
      const file = await open('a.scm')
      file.type('never stored')
      file.document.destroy()
      expect(server.statusOf(file.docId)).toBeUndefined()
      expect(decode(await server.read({ projectId: ADA, name: 'a.scm' }))).toBe('one')
      expect((await open('a.scm')).text()).toBe('one')
    })
  })
})
