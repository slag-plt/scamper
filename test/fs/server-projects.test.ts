import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { memoryStores } from '../../server/src/store'
import { ServerProjects } from '../../src/fs/server-projects'
import { NotSignedInError } from '../../src/fs/session'
import { ServerUnreachableError } from '../../src/fs/unreachable'
import { answer, BASE_URL } from '../stubs/file-server'
import { testProjects } from './projects-contract'

afterEach(() => { vi.unstubAllGlobals() })

describe('the projects of an account', () => {
  testProjects(() => {
    const stores = memoryStores()
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => answer(stores, input, init))
    return new ServerProjects(BASE_URL)
  })
})

describe('who else has a project', () => {
  let projects: ServerProjects
  let stores: ReturnType<typeof memoryStores>
  let lab: string

  beforeEach(async () => {
    stores = memoryStores()
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => answer(stores, input, init))
    projects = new ServerProjects(BASE_URL)
    lab = await projects.create('lab')
  })

  test('are those that have followed a link, until its owner takes it away', async () => {
    const { links: { edit = '' } } = await projects.addLink(lab, 'edit')
    const { links } = await projects.addLink(lab, 'view')
    expect(links).toEqual({ edit, view: expect.any(String) as unknown })
    await stores.shares.follow('a/b', edit)
    await stores.shares.follow('Ben', links.view ?? '')
    const members = [
      { id: 'a/b', name: 'a/b', access: 'edit' }, { id: 'Ben', name: 'Ben', access: 'view' },
    ]
    expect(await projects.sharingOf(lab)).toEqual({ links, members })
    expect(await projects.removeLink(lab, 'view')).toEqual({ links: { edit }, members })
    // An id can be anything. Those who are removed know the links, which end with that.
    expect(await projects.removeMember(lab, 'a/b')).toEqual({ links: {}, members: [members[1]] })
    await projects.addLink(lab, 'edit')
    expect(await projects.stopSharing(lab)).toEqual({ links: {}, members: [] })
    expect(await projects.sharingOf(lab)).toEqual({ links: {}, members: [] })
  })

  test('can give up one of someone else\'s, but not change who has it', async () => {
    await stores.projects.create({ id: 'theirs', ownerId: 'Ben', name: 'theirs' })
    await stores.shares.addLink('theirs', 'view')
    const { links: { view = '' } } = await stores.shares.sharingOf('theirs')
    expect(await projects.join(view)).toEqual({ id: 'theirs' })
    const listed = async () => (await projects.list()).map(({ id }) => id)
    expect(await listed()).toContain('theirs')
    const refusal = 'Only the owner of this project can do that'
    for (const change of [
      () => projects.sharingOf('theirs'),
      () => projects.addLink('theirs', 'edit'),
      () => projects.stopSharing('theirs'),
    ]) await expect(change()).rejects.toThrow(/You can only look|Only the owner/)
    await stores.shares.remove('theirs')
    await stores.shares.addLink('theirs', 'edit')
    const { links: { edit = '' } } = await stores.shares.sharingOf('theirs')
    await projects.join(edit)
    await expect(projects.sharingOf('theirs')).rejects.toThrow(refusal)
    await projects.leave('theirs')
    expect(await listed()).not.toContain('theirs')
  })

  test('do not get more by a link that leads nowhere', async () => {
    expect(await projects.join('ended')).toBeUndefined()
    await expect(projects.leave(lab)).rejects.toThrow()
    vi.stubGlobal('fetch', () => Promise.resolve(new Response('{}', { status: 401 })))
    await expect(projects.join('ended')).rejects.toThrow(NotSignedInError)
    vi.stubGlobal('fetch', () =>
      Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 })))
    await expect(projects.join('ended')).rejects.toThrow('It broke')
  })
})

test.each([
  ['a session that has ended', 401, NotSignedInError],
  ['a server that is away', 502, ServerUnreachableError],
  ['a server that fails', 500, 'The server answered 500.'],
])('%s is told apart from other failures', async (_, status, kind) => {
  vi.stubGlobal('fetch', () => Promise.resolve(new Response('{}', { status })))
  const projects = new ServerProjects(BASE_URL)
  await expect(projects.list()).rejects.toThrow(kind)
  // Which does not mean that there is none.
  await expect(projects.find('lab')).rejects.toThrow(kind)
})
