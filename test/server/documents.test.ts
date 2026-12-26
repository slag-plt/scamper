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
import { DocumentEnded, Documents, MAX_NEW_LENGTH } from '../../server/src/documents'
import {
  MariaDbDocumentStore,
  MariaDbFileStore,
  MariaDbHistoryStore,
} from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import type { DocumentStore, FileStore, HistoryStore } from '../../server/src/stores'
import { DATABASE_URL, emptyDatabase } from './database'

const ADA = 'user-ada'
const GRACE = 'user-grace'

const bytes = (contents: string) => new TextEncoder().encode(contents)
/** Without dropping a byte order mark, unlike the server. */
const decode = (contents: Uint8Array | undefined) =>
  contents && new TextDecoder('utf-8', { ignoreBOM: true }).decode(contents)

interface Storage {
  files: FileStore
  history: HistoryStore
  documents: DocumentStore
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
          files: new MariaDbFileStore(sql),
          history: new MariaDbHistoryStore(sql),
          documents: new MariaDbDocumentStore(sql),
        }
      } else {
        const { files, history, documentStore } = memoryStores()
        storage = { files, history, documents: documentStore }
      }
      server = new Documents(storage, true)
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
      const opened = await documents.open({ owner: ADA, name })
      if (typeof opened !== 'object') throw new Error(`Did not open: ${String(opened)}`)
      return opened.docId
    }

    /** Loads the document of a file, as when the first page opens it. */
    async function open(name: string, documents = server) {
      const docId = await idOf(name, documents)
      const document = new Y.Doc()
      const events: string[] = []
      await documents.load(docId, document, {
        onStored: ({ fingerprint: print }) => {
          events.push(print === fingerprint(textIn(document).toJSON()) ? 'stored' : 'behind')
        },
        onRenamed: (to) => { events.push(`renamed ${to}`) },
        onAccessChanged: () => Promise.resolve(),
        onEnded: (why) => { events.push(why) },
      })
      const text = textIn(document)
      return {
        docId,
        document,
        events,
        text: () => text.toJSON(),
        type: (contents: string) => { editTo(text, contents) },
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
        const other = new Documents(storage, true)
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
          expect(await server.open({ owner: ADA, name }), name).toBe('not-a-document')
        }
        expect(await server.open({ owner: ADA, name: 'none.scm' })).toBeUndefined()
        expect(await server.open({ owner: GRACE, name: 'a.png' })).toBeUndefined()
      })

      test('is not offered where live editing is off', async () => {
        await put('a.scm', 'one')
        const off = new Documents(storage, false)
        expect(await off.open({ owner: ADA, name: 'a.scm' })).toBe('off')
      })

      test('a document that has grown past the limit for new ones still opens', async () => {
        await put('a.txt', 'x')
        const file = await open('a.txt')
        file.type('x'.repeat(MAX_NEW_LENGTH + 1))
        await file.store()
        const later = await open('a.txt', new Documents(storage, true))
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
          expect(await server.ownerOf(other)).toBeUndefined()
        }
      })

      test('tells whose a document is', async () => {
        await put('a.scm', 'one')
        expect(await server.ownerOf(await idOf('a.scm'))).toBe(ADA)
        expect(await server.ownerOf('none')).toBeUndefined()
        await expect(
          server.load('none', new Y.Doc(), {
            onStored: vi.fn(), onRenamed: vi.fn(), onAccessChanged: vi.fn(), onEnded: vi.fn(),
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
        const later = await open('a.scm', new Documents(storage, true))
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
        expect((await open('a.scm', new Documents(storage, true))).text()).toBe('\uFEFFone')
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
          const later = await open('a.scm', new Documents(storage, true))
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
        await expect(open('a.scm', new Documents(storage, true)))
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
          onStored: vi.fn(), onRenamed: vi.fn(), onAccessChanged: vi.fn(), onEnded: vi.fn(),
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
    })

    describe('a whole file, while it is open', () => {
      const file = { owner: ADA, name: 'a.scm' }

      test('is read as it is on the pages', async () => {
        await put('a.scm', 'one')
        const { type } = await open('a.scm')
        type('two')
        expect(decode(await server.read(file))).toBe('two')
        expect(await server.read({ owner: GRACE, name: 'a.scm' })).toBeUndefined()
        expect(await server.read({ owner: ADA, name: 'none.scm' })).toBeUndefined()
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
        expect(await versions('a.scm')).toEqual(['two'])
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

      test('stays open when it is renamed', async () => {
        await put('a.scm', 'one')
        const { type, store, events } = await open('a.scm')
        type('two')
        expect(await server.rename(file, 'labs/b.scm')).toBe(true)
        await store('forced')
        expect(events).toEqual(['renamed labs/b.scm', 'stored'])
        expect(await stored('labs/b.scm')).toBe('two')
        expect(await stored('a.scm')).toBeUndefined()
        expect(await versions('labs/b.scm')).toEqual(['two'])
        expect(await versions('a.scm')).toEqual([])
      })

      test('is over when another file takes its name', async () => {
        await put('a.scm', 'one')
        await put('b.scm', 'other')
        const { type, store, events } = await open('a.scm')
        const other = await open('b.scm')
        type('two')
        expect(await server.rename({ owner: ADA, name: 'b.scm' }, 'a.scm')).toBe(true)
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
        expect(await server.rename({ owner: ADA, name: 'none.scm' }, 'a.scm')).toBe(false)
        expect(await server.rename(file, 'a.scm')).toBe(false)
        expect(events).toEqual([])
        expect(await stored('a.scm')).toBe('one')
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
        expect(await versions('a.scm')).toEqual(['two'])
        expect((await storage.history.index(ADA, 'a.scm')).deletedAt).toBeDefined()
        expect(await server.remove(file, new Date())).toBe(false)
      })

      // MariaDB takes these for the same name.
      test.runIf(isMariaDb)('is found by a name with a space after it', async () => {
        await put('a.scm', 'one')
        const { type } = await open('a.scm')
        type('two')
        expect(decode(await server.read({ owner: ADA, name: 'a.scm ' }))).toBe('two')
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
        await expect(server.remove({ owner: ADA, name: 'a.scm' }, new Date()))
          .rejects.toThrow('locked')
        expect(await stored('a.scm')).toBe('two')
      })

      test('knows whether it has a text, to the letter', async () => {
        await storage.history.record(ADA, 'a.scm', 'One', new Date(), true)
        await storage.history.record(ADA, 'a.scm', 'two', new Date(), true)
        expect(await storage.history.has(ADA, 'a.scm', 'One')).toBe(true)
        for (const [owner, name, text] of [
          [ADA, 'a.scm', 'one'], [ADA, 'b.scm', 'One'], [GRACE, 'a.scm', 'One'],
        ]) {
          expect(await storage.history.has(owner, name, text)).toBe(false)
        }
      })
    })

    test('without live editing, one file does not wait for another', async () => {
      const off = new Documents(storage, false)
      let finish = () => { /* replaced below */ }
      const removing = vi.spyOn(storage.files, 'remove').mockImplementation(
        () => new Promise((resolve) => { finish = () => { resolve(true) } }))
      const removed = off.remove({ owner: ADA, name: 'a.scm' }, new Date())
      await vi.waitFor(() => { expect(removing).toHaveBeenCalled() })
      expect(await off.write({ owner: ADA, name: 'b.scm' }, bytes('one'))).toBe(true)
      finish()
      await removed
    })

    test('a document is let go of when it is destroyed', async () => {
      await put('a.scm', 'one')
      const file = await open('a.scm')
      file.type('never stored')
      file.document.destroy()
      expect(server.statusOf(file.docId)).toBeUndefined()
      expect(decode(await server.read({ owner: ADA, name: 'a.scm' }))).toBe('one')
      expect((await open('a.scm')).text()).toBe('one')
    })
  })
})
