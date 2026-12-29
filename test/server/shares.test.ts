// @vitest-environment node

// Whom a project is shared with, and what that lets them do (#903), in memory and against
// a real MariaDB (which is skipped without one, see mariadb-stores.test.ts). What a page
// with a file open sees of it is live-documents.test.ts's business, and what the routes
// answer projects.test.ts's.

import { randomUUID } from 'node:crypto'

import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import type { Access, Role } from '../../src/fs/projects'
import { deleteAccount } from '../../server/src/accounts'
import type { SharingStore, Stores } from '../../server/src/stores'
import { memoryStores } from '../../server/src/store'
import { DATABASE_URL, emptyDatabase, storesIn } from './database'

const ADA = 'user-ada'
const GRACE = 'user-grace'
const ALAN = 'user-alan'

let sql: SqlPool
let stores: Stores
/** A project of Ada's. */
let lab: string

/** @returns the link to a project, made if there is none */
async function linkTo(access: Access, project = lab): Promise<string> {
  await stores.shares.addLink(project, access)
  return (await stores.shares.sharingOf(project)).links[access] ?? ''
}

async function join(userId: string, access: Access, project = lab): Promise<void> {
  expect(await stores.shares.follow(userId, await linkTo(access, project)))
    .toEqual({ id: project })
}

/** @returns what `userId` is in a project, which their list has to agree with */
async function roleOf(userId: string, project = lab): Promise<Role | undefined> {
  const role = await stores.projects.roleOf(userId, project)
  const listed = (await stores.projects.list(userId)).find(({ id }) => id === project)
  expect(listed?.role).toBe(role)
  return role
}

async function makeDatabase() {
  sql = await emptyDatabase('shares', [])
  for (const id of [ADA, GRACE, ALAN]) {
    await sql.query('INSERT INTO user (id, name) VALUES (?, ?)', [id, id])
  }
}

/** @returns the id of a new project */
async function make(ownerId: string, name: string): Promise<string> {
  const id = randomUUID()
  await stores.projects.create({ id, ownerId, name })
  return id
}

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('sharing %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    beforeAll(async () => {
      if (isMariaDb) await makeDatabase()
    })

    afterAll(async () => {
      if (isMariaDb) await sql.end()
    })

    beforeEach(async () => {
      if (isMariaDb) await sql.query('DELETE FROM projects')
      stores = isMariaDb ? storesIn(sql) : memoryStores()
      lab = await make(ADA, 'Lab')
    })

    test('a project is only its owner\'s to begin with', async () => {
      expect(await stores.shares.sharingOf(lab)).toEqual({ links: {}, members: [] })
      expect([await roleOf(ADA), await roleOf(GRACE)]).toEqual(['owner', undefined])
    })

    test('a link stays the same until it is removed', async () => {
      const link = await linkTo('edit')
      expect(link).toMatch(/^[\w-]{22}$/)
      expect(await linkTo('edit')).toBe(link)
      expect(await linkTo('view')).not.toBe(link)
      await stores.shares.removeLink(lab, 'edit')
      expect(Object.keys((await stores.shares.sharingOf(lab)).links)).toEqual(['view'])
      expect(await stores.shares.follow(GRACE, link)).toBeUndefined()
      expect(await linkTo('edit')).not.toBe(link)
    })

    test.each(['edit', 'view'] as const)('a link to %s gives that and no more', async (access) => {
      await join(GRACE, access)
      expect([await roleOf(GRACE), await roleOf(ALAN), await roleOf(ADA)])
        .toEqual([access, undefined, 'owner'])
      expect((await stores.shares.sharingOf(lab)).members)
        .toEqual([{ id: GRACE, name: GRACE, access }])
    })

    test('everyone who has a project sees who else does, its owner first', async () => {
      await join(GRACE, 'edit')
      await join(ALAN, 'view')
      const seen = await Promise.all([ADA, GRACE, ALAN].map(async (userId) => {
        const listed = (await stores.projects.list(userId)).find(({ id }) => id === lab)
        return [listed?.owner, listed?.others]
      }))
      expect(seen).toEqual([[ADA, [GRACE, ALAN]], [ADA, [ADA, ALAN]], [ADA, [ADA, GRACE]]])
    })

    test('a link leads the project\'s owner to it, who does not become a member', async () => {
      await join(ADA, 'view')
      expect(await roleOf(ADA)).toBe('owner')
      expect((await stores.shares.sharingOf(lab)).members).toEqual([])
    })

    test('a link has to match to the letter', async () => {
      const link = await linkTo('edit')
      const swapped = link.replace(/[a-z]/gi, (letter) =>
        letter === letter.toLowerCase() ? letter.toUpperCase() : letter.toLowerCase())
      for (const other of ['', `${link} `, swapped, link.slice(1)]) {
        expect(await stores.shares.follow(GRACE, other)).toBeUndefined()
      }
    })

    test('a Scratch project stays private', async () => {
      const scratch = await stores.projects.scratchOf(ADA)
      expect(await stores.shares.addLink(scratch, 'edit')).toBe(false)
      expect(await stores.shares.sharingOf(scratch)).toEqual({ links: {}, members: [] })
      expect(await stores.shares.addLink('none', 'edit')).toBe(false)
    })

    test('following a second link can add to what one may do, and takes nothing', async () => {
      await join(GRACE, 'view')
      await join(GRACE, 'edit')
      expect(await roleOf(GRACE)).toBe('edit')
      await join(GRACE, 'view')
      expect(await roleOf(GRACE)).toBe('edit')
    })

    test('whoever has followed a link keeps the project when it is removed', async () => {
      await join(GRACE, 'edit')
      await stores.shares.removeLink(lab, 'edit')
      expect(await roleOf(GRACE)).toBe('edit')
    })

    test('removing someone takes it from them only, for good', async () => {
      const links = [await linkTo('edit'), await linkTo('view')]
      await join(GRACE, 'edit')
      await join(ALAN, 'view')
      await stores.shares.remove(lab, GRACE)
      expect(await stores.shares.sharingOf(lab)).toEqual({
        links: {}, members: [{ id: ALAN, name: ALAN, access: 'view' }],
      })
      expect([await roleOf(GRACE), await roleOf(ALAN)]).toEqual([undefined, 'view'])
      for (const link of links) {
        expect(await stores.shares.follow(GRACE, link)).toBeUndefined()
      }
    })

    test('no longer sharing takes it from everyone but its owner', async () => {
      await join(GRACE, 'edit')
      await join(ALAN, 'view')
      await stores.shares.remove(lab)
      expect(await stores.shares.sharingOf(lab)).toEqual({ links: {}, members: [] })
      expect([await roleOf(ADA), await roleOf(GRACE), await roleOf(ALAN)])
        .toEqual(['owner', undefined, undefined])
    })

    test('leaving gives up the project for oneself', async () => {
      await join(GRACE, 'edit')
      await join(ALAN, 'edit')
      expect(await stores.shares.leave(GRACE, lab)).toBe(true)
      expect(await stores.shares.leave(GRACE, lab)).toBe(false)
      expect(await stores.shares.leave(ADA, lab)).toBe(false)
      expect([await roleOf(ADA), await roleOf(GRACE), await roleOf(ALAN)])
        .toEqual(['owner', undefined, 'edit'])
    })

    test('leaving one project leaves no other', async () => {
      const other = await make(ADA, 'Other')
      await join(GRACE, 'edit')
      await join(GRACE, 'edit', other)
      await stores.shares.leave(GRACE, lab)
      expect([await roleOf(GRACE), await roleOf(GRACE, other)]).toEqual([undefined, 'edit'])
    })

    test('a project is in the list again once its link is followed again', async () => {
      const other = await make(ADA, 'Other')
      const isArchived = async (id = lab) =>
        (await stores.projects.list(GRACE)).find((entry) => entry.id === id)?.isArchived
      for (const id of [lab, other]) {
        await join(GRACE, 'edit', id)
        await stores.projects.setArchived(GRACE, id, true)
      }
      await stores.projects.setArchived(ADA, lab, true)
      await stores.shares.remove(lab, GRACE)
      await join(GRACE, 'view')
      expect([await isArchived(), await isArchived(other)]).toEqual([false, true])
      // For whoever follows it only.
      expect((await stores.projects.list(ADA)).find(({ id }) => id === lab)?.isArchived).toBe(true)
    })

    test('a link says what it leads to, and nobody joins by that', async () => {
      const { name } = await stores.projects.infoOf(lab) ?? {}
      const view = await linkTo('view')
      const edit = await linkTo('edit')
      const invitation = async (userId: string, link: string) => {
        const before = await roleOf(userId)
        const found = await stores.shares.invitation(userId, link)
        expect(await roleOf(userId)).toBe(before)
        return found
      }
      const toView = { name, owner: ADA, access: 'view' }
      const toEdit = { name, owner: ADA, access: 'edit' }
      expect(await invitation(GRACE, view)).toEqual({ ...toView, isTheirs: false })
      expect(await invitation(ADA, view)).toEqual({ ...toView, isTheirs: true })
      await join(GRACE, 'view')
      expect(await invitation(GRACE, view)).toEqual({ ...toView, isTheirs: true })
      // It would let her do more.
      expect(await invitation(GRACE, edit)).toEqual({ ...toEdit, isTheirs: false })
      await join(GRACE, 'edit')
      expect(await invitation(GRACE, view)).toEqual({ ...toView, isTheirs: true })
      await stores.shares.removeLink(lab, 'view')
      expect(await invitation(ALAN, view)).toBeUndefined()
    })

    test('a link that ends as it is followed leads nowhere', async () => {
      const link = await linkTo('edit')
      const store = Reflect.get(stores.shares, 'store') as SharingStore
      const linked = store.linked.bind(store)
      vi.spyOn(store, 'linked').mockImplementationOnce(async (token) => {
        const found = await linked(token)
        await stores.shares.removeLink(lab, 'edit')
        return found
      })
      expect(await stores.shares.follow(GRACE, link)).toBeUndefined()
      expect(await roleOf(GRACE)).toBeUndefined()
    })

    test('puts a project out of the way for oneself only', async () => {
      await join(GRACE, 'edit')
      await stores.projects.setArchived(GRACE, lab, true)
      expect(await stores.projects.list(GRACE)).toMatchObject([{ id: lab, isArchived: true }])
      expect(await stores.projects.list(ADA)).toMatchObject([{ id: lab, isArchived: false }])
    })

    test('one project\'s sharing is not another\'s', async () => {
      const other = await make(ADA, 'Private')
      const theirs = await make(ALAN, 'Lab')
      await join(GRACE, 'edit')
      await join(GRACE, 'view', theirs)
      expect([await roleOf(GRACE, other), await roleOf(GRACE, theirs)])
        .toEqual([undefined, 'view'])
      await stores.shares.remove(theirs)
      await stores.shares.remove(other, GRACE)
      expect(await roleOf(GRACE)).toBe('edit')
      expect((await stores.shares.sharingOf(lab)).links).toHaveProperty('edit')
    })

    test('each person archives it for themselves', async () => {
      await join(GRACE, 'view')
      await stores.projects.setArchived(GRACE, lab, true)
      const isArchived = async (userId: string) =>
        (await stores.projects.list(userId)).find(({ id }) => id === lab)?.isArchived
      expect([await isArchived(ADA), await isArchived(GRACE)]).toEqual([false, true])
    })

    test('it is not deleted while others have it, and its links go with it', async () => {
      await join(GRACE, 'view')
      const link = await linkTo('edit')
      expect(await stores.projects.remove(lab)).toBe(false)
      expect(await roleOf(GRACE)).toBe('view')
      await stores.shares.leave(GRACE, lab)
      expect(await stores.projects.remove(lab)).toBe(true)
      expect(await stores.shares.follow(ALAN, link)).toBeUndefined()
    })

    test('nobody gets in as the project stops being shared', async () => {
      for (let i = 0; i < 20; i++) {
        const link = await linkTo('edit')
        await Promise.all([
          stores.shares.follow(GRACE, link),
          stores.shares.remove(lab),
          stores.shares.follow(ALAN, link),
        ])
        expect((await stores.shares.sharingOf(lab)).members).toEqual([])
      }
    })

    test('a class can follow a link at once', async () => {
      const link = await linkTo('edit')
      await Promise.all(Array.from({ length: 30 }, (_each, i) =>
        stores.shares.follow(i % 2 === 0 ? GRACE : ALAN, link)))
      expect((await stores.shares.sharingOf(lab)).members).toHaveLength(2)
    })
  })
})

describe.skipIf(DATABASE_URL === undefined)('when an owner\'s account goes', () => {
  beforeAll(makeDatabase)
  afterAll(async () => { await sql.end() })

  beforeEach(async () => {
    await sql.query('DELETE FROM projects')
    await sql.query('INSERT IGNORE INTO user (id, name) VALUES (?, ?)', [ADA, ADA])
    stores = storesIn(sql)
    lab = await make(ADA, 'Lab')
  })

  test('a project goes to whoever may edit it and joined first', async () => {
    const BEN = 'user-ben'
    await sql.query('INSERT INTO user (id, name) VALUES (?, ?)', [BEN, BEN])
    await stores.documents.write(
      { projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    for (const [userId, access] of [[BEN, 'view'], [GRACE, 'edit'], [ALAN, 'edit']] as const) {
      await join(userId, access)
      await new Promise((resolve) => setTimeout(resolve, 5))
    }
    await deleteAccount(sql, ADA)
    expect([await roleOf(ADA), await roleOf(BEN), await roleOf(GRACE), await roleOf(ALAN)])
      .toEqual([undefined, 'view', 'owner', 'edit'])
    expect((await stores.shares.sharingOf(lab)).members.map(({ id }) => id)).toEqual([BEN, ALAN])
    expect(await stores.files.list(lab)).toHaveLength(1)
  })

  test('following a link again is not joining later', async () => {
    for (const userId of [GRACE, ALAN, GRACE]) {
      await join(userId, 'edit')
      await new Promise((resolve) => setTimeout(resolve, 5))
    }
    await deleteAccount(sql, ADA)
    expect([await roleOf(GRACE), await roleOf(ALAN)]).toEqual(['owner', 'edit'])
  })

  test('joining is tried again if another transaction gets in its way', async () => {
    const link = await linkTo('edit')
    const getConnection = sql.getConnection.bind(sql)
    vi.spyOn(sql, 'getConnection').mockImplementationOnce(async () => {
      const connection = await getConnection()
      vi.spyOn(connection, 'query')
        .mockRejectedValueOnce(Object.assign(new Error('Deadlock found'), { errno: 1213 }))
      return connection
    })
    expect(await stores.shares.follow(GRACE, link)).toEqual({ id: lab })
    vi.restoreAllMocks()
  })

  test('nobody loses a project by joining as it goes to someone else', async () => {
    const link = await linkTo('edit')
    for (let i = 0; i < 20; i++) {
      const owner = `owner-${i}`
      await sql.query('INSERT INTO user (id) VALUES (?)', [owner])
      await sql.query('UPDATE projects SET owner_id = ?', [owner])
      await sql.query('DELETE FROM project_members')
      await join(GRACE, 'edit')
      await Promise.all([
        deleteAccount(sql, owner),
        ...[1, 2, 3].map(() => stores.shares.follow(GRACE, link)),
      ])
      expect(await roleOf(GRACE)).toBe('owner')
    }
  })

  test('also if two joined at the same moment, and to one of them only', async () => {
    await join(GRACE, 'edit')
    await join(ALAN, 'edit')
    await sql.query('UPDATE project_members SET joined_at = NOW()')
    await deleteAccount(sql, ADA)
    expect([await roleOf(ALAN), await roleOf(GRACE)]).toEqual(['owner', 'edit'])
  })

  test('nobody gets one that they may only view, nor those of others', async () => {
    const theirs = await make(ALAN, 'Theirs')
    await join(GRACE, 'view')
    await join(GRACE, 'edit', theirs)
    await join(ADA, 'edit', theirs)
    await stores.projects.scratchOf(ADA)
    await deleteAccount(sql, ADA)
    expect(await stores.projects.list(GRACE)).toMatchObject([{ id: theirs, role: 'edit' }])
    expect(await roleOf(ALAN, theirs)).toBe('owner')
  })
})
