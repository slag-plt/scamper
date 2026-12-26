// @vitest-environment node

// Who may open which file (#903), in memory and against a real MariaDB (which is
// skipped without one, see mariadb-stores.test.ts). What a page with a file open sees
// of it is live-documents.test.ts's business.

import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, beforeAll, beforeEach, describe, expect, test } from 'vitest'

import type { Access, SharedFile } from '../../src/live/sharing'
import { Documents } from '../../server/src/documents'
import {
  MariaDbDocumentStore,
  MariaDbFileStore,
  MariaDbHistoryStore,
  MariaDbShareStore,
} from '../../server/src/mariadb-stores'
import { Shares } from '../../server/src/shares'
import { memoryStores } from '../../server/src/store'
import { DATABASE_URL, emptyDatabase } from './database'

const ADA = 'user-ada'
const GRACE = 'user-grace'
const ALAN = 'user-alan'

const LAB = { owner: ADA, name: 'lab.scm' }

let sql: SqlPool

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('sharing %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    let documents: Documents
    let shares: Shares

    beforeAll(async () => {
      if (isMariaDb) sql = await emptyDatabase('shares', [ADA, GRACE, ALAN])
    })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    beforeEach(async () => {
      if (isMariaDb) {
        await sql.query('DELETE FROM files')
        documents = new Documents({
          files: new MariaDbFileStore(sql),
          history: new MariaDbHistoryStore(sql),
          documents: new MariaDbDocumentStore(sql),
        }, true)
        shares = new Shares(new MariaDbShareStore(sql), documents)
      } else {
        ({ documents, shares } = memoryStores(true))
      }
      await put(LAB)
    })

    const put = (file: { owner: string; name: string }) =>
      documents.write(file, new TextEncoder().encode('one'))

    /** @returns the link to a file, made if there is none */
    async function linkTo(access: Access, file = LAB): Promise<string> {
      await shares.addLink(file, access)
      return (await shares.sharingOf(file))?.links[access] ?? ''
    }

    async function join(userId: string, access: Access, file = LAB): Promise<SharedFile> {
      const linked = await shares.follow(userId, await linkTo(access, file))
      if (linked?.kind !== 'shared') throw new Error('Did not join')
      return linked
    }

    /** @returns what `userId` may do with the document of a file */
    async function accessOf(userId: string, file = LAB): Promise<Access | undefined> {
      const opened = await documents.open(file)
      if (typeof opened !== 'object') throw new Error(`Did not open: ${String(opened)}`)
      return shares.accessTo(userId, opened.docId)
    }

    const namesFor = async (userId: string) =>
      (await shares.sharedWith(userId)).map(({ name }) => name)

    test('a file is only its owner\'s to begin with', async () => {
      expect(await shares.sharingOf(LAB)).toEqual({ links: {}, members: [] })
      expect(await accessOf(ADA)).toBe('edit')
      expect(await accessOf(GRACE)).toBeUndefined()
      expect(await shares.accessTo(ADA, 'no-such-document')).toBeUndefined()
    })

    test('a link stays the same until it is removed', async () => {
      const link = await linkTo('edit')
      expect(link).toMatch(/^[\w-]{22}$/)
      expect(await linkTo('edit')).toBe(link)
      expect(await linkTo('view')).not.toBe(link)
      await shares.removeLink(LAB, 'edit')
      expect(Object.keys((await shares.sharingOf(LAB))?.links ?? {})).toEqual(['view'])
      expect(await shares.follow(GRACE, link)).toBeUndefined()
      expect(await linkTo('edit')).not.toBe(link)
    })

    test.each(['edit', 'view'] as const)('a link to %s gives that and no more', async (access) => {
      const file = await join(GRACE, access)
      expect(file).toEqual({
        kind: 'shared', id: file.id, name: 'lab.scm', owner: ADA, access,
      })
      expect(await accessOf(GRACE)).toBe(access)
      expect(await accessOf(ALAN)).toBeUndefined()
      expect(await shares.sharedWith(GRACE)).toEqual([
        { id: file.id, name: 'lab.scm', owner: ADA, access },
      ])
      expect((await shares.sharingOf(LAB))?.members).toEqual([{ id: GRACE, name: GRACE, access }])
    })

    test('a link leads its own file\'s owner to that', async () => {
      expect(await shares.follow(ADA, await linkTo('view'))).toEqual({
        kind: 'mine', name: 'lab.scm',
      })
      expect((await shares.sharingOf(LAB))?.members).toEqual([])
    })

    test('a link has to match to the letter', async () => {
      const link = await linkTo('edit')
      const swapped = link.replace(/[a-z]/gi, (letter) =>
        letter === letter.toLowerCase() ? letter.toUpperCase() : letter.toLowerCase())
      for (const other of ['', `${link} `, swapped, link.slice(1)]) {
        expect(await shares.follow(GRACE, other)).toBeUndefined()
      }
    })

    test('following a second link can add to what one may do, and takes nothing', async () => {
      await join(GRACE, 'view')
      await join(GRACE, 'edit')
      expect(await accessOf(GRACE)).toBe('edit')
      expect((await join(GRACE, 'view')).access).toBe('edit')
      expect(await accessOf(GRACE)).toBe('edit')
    })

    test('whoever has followed a link keeps the file when it is removed', async () => {
      await join(GRACE, 'edit')
      await shares.removeLink(LAB, 'edit')
      expect(await accessOf(GRACE)).toBe('edit')
    })

    test('removing someone takes it from them only, for good', async () => {
      const links = [await linkTo('edit'), await linkTo('view')]
      const { id } = await join(GRACE, 'edit')
      await join(ALAN, 'view')
      await shares.remove(LAB, GRACE)
      expect(await shares.sharingOf(LAB)).toEqual({
        links: {}, members: [{ id: ALAN, name: ALAN, access: 'view' }],
      })
      expect(await accessOf(GRACE)).toBeUndefined()
      expect(await shares.find(GRACE, id)).toBeUndefined()
      for (const link of links) expect(await shares.follow(GRACE, link)).toBeUndefined()
    })

    test('no longer sharing takes it from everyone', async () => {
      await join(GRACE, 'edit')
      await join(ALAN, 'view')
      await shares.remove(LAB)
      expect(await shares.sharingOf(LAB)).toEqual({ links: {}, members: [] })
      expect([await namesFor(GRACE), await namesFor(ALAN)]).toEqual([[], []])
      expect(await accessOf(ADA)).toBe('edit')
    })

    test('leaving gives up the file for oneself', async () => {
      const { id } = await join(GRACE, 'edit')
      await join(ALAN, 'edit')
      expect(await shares.leave(GRACE, id)).toBe(true)
      expect(await shares.leave(GRACE, id)).toBe(false)
      expect([await namesFor(GRACE), await namesFor(ALAN)]).toEqual([[], ['lab.scm']])
    })

    test('a file goes by its id to the letter', async () => {
      const { id } = await join(GRACE, 'edit')
      for (const other of [`${id}a`, `0${id}`, `${id} `, '']) {
        expect(await shares.find(GRACE, other)).toBeUndefined()
        expect(await shares.leave(GRACE, other)).toBe(false)
      }
      expect(await namesFor(GRACE)).toEqual(['lab.scm'])
    })

    test('one file\'s sharing is not another\'s', async () => {
      const other = { owner: ADA, name: 'private.scm' }
      const theirs = { owner: ALAN, name: 'lab.scm' }
      await put(other)
      await put(theirs)
      await join(GRACE, 'edit')
      await join(GRACE, 'view', theirs)
      expect(await accessOf(GRACE, other)).toBeUndefined()
      expect(await accessOf(GRACE, theirs)).toBe('view')
      await shares.remove(theirs)
      await shares.remove(other, GRACE)
      expect(await accessOf(GRACE)).toBe('edit')
      expect((await shares.sharingOf(LAB))?.links).toHaveProperty('edit')
    })

    test('it stays with a file that is saved or renamed, and goes with one that is deleted',
      async () => {
        const { id } = await join(GRACE, 'edit')
        const link = await linkTo('edit')
        await put(LAB)
        await documents.rename(LAB, 'lab 2.scm')
        expect(await shares.find(GRACE, id)).toMatchObject({ name: 'lab 2.scm', owner: ADA })
        expect(await shares.sharingOf(LAB)).toBeUndefined()

        await documents.remove({ owner: ADA, name: 'lab 2.scm' }, new Date())
        expect(await namesFor(GRACE)).toEqual([])
        expect(await shares.follow(ALAN, link)).toBeUndefined()
        // A new file with the old name is another one.
        await put({ owner: ADA, name: 'lab 2.scm' })
        expect(await namesFor(GRACE)).toEqual([])
      })

    test('sharing a file that is not there does nothing', async () => {
      const none = { owner: ADA, name: 'none.scm' }
      await shares.addLink(none, 'edit')
      await shares.removeLink(none, 'edit')
      await shares.remove(none)
      expect(await shares.sharingOf(none)).toBeUndefined()
    })

    test('nobody gets in as the file stops being shared', async () => {
      for (let i = 0; i < 20; i++) {
        const link = await linkTo('edit')
        await Promise.all([shares.follow(GRACE, link), shares.remove(LAB), shares.follow(ALAN, link)])
        expect((await shares.sharingOf(LAB))?.members).toEqual([])
      }
    })

    test('a class can follow a link at once', async () => {
      const link = await linkTo('edit')
      await Promise.all(Array.from({ length: 30 }, (_each, i) =>
        shares.follow(i % 2 === 0 ? GRACE : ALAN, link)))
      expect((await shares.sharingOf(LAB))?.members).toHaveLength(2)
    })
  })
})
