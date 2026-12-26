import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { memoryStores } from '../../../server/src/store'
import * as Connectivity from '../../../src/app/web/connectivity'
import { readStoredConfig, writeStoredConfig } from '../../../src/app/web/ide-config'
import { missingProject, projectInAddress, withLastProject } from '../../../src/app/web/page-project'
import {
  initializeBackend,
  restart,
  serverSession,
  usesServerFiles,
} from '../../../src/app/web/server-session'
import { getBackend } from '../../../src/fs'
import { getAccount, setAccount } from '../../../src/fs/account'
import { BrowserProjects } from '../../../src/fs/browser-projects'
import { ServerProjects } from '../../../src/fs/server-projects'
import { answer, BASE_URL, SCRATCH, USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../../stubs/opfs'

// Which project a page opens as it starts (#903): on which side the files are (#357),
// and what the page's address and the browser say about it.

/** What there is at the other end. */
interface Site {
  /** Whether it has a server for files at all. */
  hasServer: boolean
  /** Whether that lets people sign in, unlike the one for development. */
  hasAccounts: boolean
  /** Whose session the browser has. */
  user: string | null
  /** Which requests get no answer, by a part of their address. */
  isAway: (url: string) => boolean
  /** Whether those take for ever, rather than fail. */
  isSilent: boolean
}

let site: Site
let stores: ReturnType<typeof memoryStores>
let sayAway: ReturnType<typeof vi.fn<() => void>>

function respond(input: string | URL | Request, init?: RequestInit): Promise<Response> {
  const url = input instanceof Request ? input.url : String(input)
  if (site.isAway(url)) {
    return new Promise((_, reject) => {
      const fail = () => { reject(new TypeError('Failed to fetch')) }
      if (site.isSilent) init?.signal?.addEventListener('abort', fail)
      else fail()
    })
  }
  if (url.endsWith('/config.json')) {
    return Promise.resolve(site.hasServer
      ? Response.json({ serverUrl: BASE_URL })
      : new Response('', { status: 404 }))
  }
  if (url.endsWith('/auth/methods')) {
    return Promise.resolve(Response.json({ password: site.hasAccounts }))
  }
  if (url.endsWith('/get-session')) {
    const { user } = site
    return Promise.resolve(Response.json(user && { session: { id: 's' }, user: { id: user } }))
  }
  return answer(stores, url, init)
}

beforeEach(() => {
  installMemoryStorage()
  installStorage()
  site = { hasServer: true, hasAccounts: true, user: USER, isAway: () => false, isSilent: false }
  stores = memoryStores()
  sayAway = vi.fn()
  vi.stubGlobal('fetch', respond)
})

afterEach(() => {
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/')
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  vi.useRealTimers()
  uninstallStorage()
  uninstallMemoryStorage()
})

/** Loads the page at `address`. @returns the id of the project that it opens */
async function load(address: string): Promise<string | undefined> {
  window.history.replaceState(null, '', address)
  await initializeBackend(sayAway)
  const id = getBackend().project?.id
  expect(projectInAddress()).toBe(id)
  return id
}

/** Has the browser remember that `project` was used last, for `account`. */
function used(project: string, account = '') {
  const config = { lastOpenedFilename: null, lastVersionAccessed: '1', localFilesOffered: true }
  const { lastProject } = readStoredConfig() ?? {}
  writeStoredConfig({ ...config, lastProject: { ...lastProject, [account]: project } })
}

const inAccount = (name: string) => new ServerProjects(BASE_URL).create(name)
const inBrowser = (name: string) => new BrowserProjects().create(name)
const DELETED = '6b0e9d0c-0000-4000-8000-000000000000'

describe('the files are', () => {
  test('in the browser where there is no server', async () => {
    site.hasServer = false
    expect(await load('/')).toBe('scratch')
    expect([usesServerFiles(), serverSession()]).toEqual([false, null])
  })

  test('in the browser for whoever is not signed in', async () => {
    site.user = null
    expect(await load('/')).toBe('scratch')
    expect([usesServerFiles(), serverSession()?.user, getAccount()]).toEqual([false, null, null])
  })

  test('on the server for whoever is', async () => {
    expect(await load('/')).toBe(SCRATCH)
    expect([usesServerFiles(), serverSession()?.user?.id, getAccount()]).toEqual([true, USER, USER])
  })

  test('on the server for everyone, if it has no accounts', async () => {
    site.hasAccounts = false
    expect(await load('/')).toBe(SCRATCH)
    expect([usesServerFiles(), serverSession()?.user]).toEqual([true, null])
  })
})

describe.each([
  ['the browser', null, inBrowser, 'scratch'],
  ['an account', USER, inAccount, SCRATCH],
])('in %s, a page opens', (_, user, make, scratch) => {
  beforeEach(() => { site.user = user })

  test('the project in its address, and leaves the rest of that alone', async () => {
    const id = await make('lab')
    used(scratch, user ?? '')
    expect(await load(`/ide.html?a=1&project=${id}`)).toBe(id)
    expect(window.location.pathname + window.location.search)
      .toBe(`/ide.html?a=1&project=${id}`)
    expect([getBackend().project?.name, missingProject()]).toEqual(['lab', null])
  })

  test('the one that was used last if its address has none', async () => {
    const id = await make('lab')
    used('theirs', 'someone else')
    used(id, user ?? '')
    expect(await load('/')).toBe(id)
    expect(missingProject()).toBeNull()
  })

  test('Scratch if that is not there any more', async () => {
    used(DELETED, user ?? '')
    expect(await load('/')).toBe(scratch)
    expect(missingProject()).toBeNull()
  })

  test('another one if the one in its address is not there, and tells', async () => {
    expect(await load(`/?project=${DELETED}`)).toBe(scratch)
    expect(missingProject()).toBe(DELETED)
    expect(sayAway).not.toHaveBeenCalled()
    // It is not made for that.
    expect(await new BrowserProjects().open(DELETED)).toBeUndefined()
  })
})

// As in a bookmark that was made before signing in.
test('the browser\'s Scratch in the address is as good as none for an account', async () => {
  const id = await inAccount('lab')
  used(id, USER)
  expect(await load('/?project=scratch')).toBe(id)
  expect(missingProject()).toBeNull()
})

test('a project in the browser is not shown to an account', async () => {
  const id = await inBrowser('lab')
  expect(await load(`/?project=${id}`)).toBe(SCRATCH)
  expect(missingProject()).toBe(id)
})

test('what one account has used last is not that of another', () => {
  used('mine', USER)
  used('theirs', 'someone else')
  setAccount(USER)
  const config = readStoredConfig()
  expect(config && withLastProject(config, 'newer').lastProject)
    .toEqual({ [USER]: 'newer', 'someone else': 'theirs' })
})

describe('while the server is away', () => {
  /** Loads a page that has to wait, and has the server be back once it has said so. */
  async function loadLate(address: string, isAway: Site['isAway']) {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout'] })
    site.isAway = isAway
    const loading = load(address)
    await vi.waitFor(() => { expect(sayAway).toHaveBeenCalled() })
    await vi.advanceTimersByTimeAsync(10_000)
    const before = window.location.search
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    const id = await loading
    expect(sayAway).toHaveBeenCalledOnce()
    return { id, before }
  }

  test.each([
    ['at all', () => true],
    ['whether there is one', (url: string) => url.endsWith('/config.json')],
    ['about the session', (url: string) => url.endsWith('/get-session')],
    ['about the projects', (url: string) => url.endsWith('/projects')],
  ])('a page for a project of an account waits if it does not answer %s', async (_, isAway) => {
    const project = await inAccount('lab')
    expect(await loadLate(`/?project=${project}`, isAway))
      .toEqual({ id: project, before: `?project=${project}` })
    expect(missingProject()).toBeNull()
  })

  test('so does any page once it knows that someone is signed in', async () => {
    const { id } = await loadLate('/', (url) => url.endsWith('/projects'))
    expect(id).toBe(SCRATCH)
  })

  test('one for the browser\'s files does not', async () => {
    site.isAway = () => true
    const id = await inBrowser('lab')
    expect(await load(`/?project=${id}`)).toBe(id)
    expect(await load('/?project=scratch')).toBe('scratch')
    expect(await load('/')).toBe('scratch')
    expect(sayAway).not.toHaveBeenCalled()
    expect(usesServerFiles()).toBe(false)
  })

  test('nor does one with no storage of its own go on with nothing', async () => {
    const project = await inAccount('lab')
    uninstallStorage()
    expect((await loadLate(`/?project=${project}`, () => true)).id).toBe(project)
    installStorage()
  })

  test('whoever is signed out by the time that it is back has the browser\'s files', async () => {
    const project = await inAccount('lab')
    const late = loadLate(`/?project=${project}`, () => true)
    site.user = null
    expect((await late).id).toBe('scratch')
    expect(missingProject()).toBe(project)
  })

  // Which is where the page that waits offers to go.
  test.each(['/config.json', '/auth/methods', '/get-session', '/projects'])(
    'the browser\'s Scratch opens if there is no answer from %s', async (part) => {
      // As someone who is signed in has it from an earlier try.
      setAccount(USER)
      site.isAway = (url) => url.endsWith(part)
      expect(await load('/?project=scratch')).toBe('scratch')
      expect(sayAway).not.toHaveBeenCalled()
      expect([usesServerFiles(), serverSession()?.user ?? null, getAccount()])
        .toEqual([false, null, null])
    })

  describe('and takes requests without ever answering', () => {
    beforeEach(() => {
      site.isSilent = true
      vi.useFakeTimers({ toFake: ['setTimeout'] })
      vi.spyOn(console, 'warn').mockReturnValue()
      vi.spyOn(AbortSignal, 'timeout').mockImplementation((ms) => {
        const controller = new AbortController()
        setTimeout(() => { controller.abort() }, ms)
        return controller.signal
      })
    })

    test.each(['/config.json', '/auth/methods', '/get-session', '/projects'])(
      'a page says so before long, at %s', async (part) => {
        const project = await inAccount('lab')
        site.isAway = (url) => url.endsWith(part)
        const loading = load(`/?project=${project}`)
        await vi.advanceTimersByTimeAsync(4000)
        expect(sayAway).not.toHaveBeenCalled()
        await vi.advanceTimersByTimeAsync(2000)
        expect(sayAway).toHaveBeenCalledOnce()
        site.isAway = () => false
        await vi.advanceTimersByTimeAsync(3000)
        expect(await loading).toBe(project)
      })

    test('and what it offers opens', async () => {
      site.isAway = () => true
      const loading = load('/?project=scratch')
      await vi.advanceTimersByTimeAsync(6000)
      expect(await loading).toBe('scratch')
    })
  })
})

test('a page without storage and without an account says why it does not start', async () => {
  site.user = null
  uninstallStorage()
  await expect(load('/')).rejects.toThrow()
  installStorage()
})

test('a page starts again with the project in its address, or without', () => {
  const location = { href: 'http://localhost/?project=lab', reload: vi.fn(), assign: vi.fn() }
  vi.stubGlobal('window', { location })
  restart(true)
  expect(location.reload).toHaveBeenCalledOnce()
  expect(location.assign).not.toHaveBeenCalled()
  restart()
  expect(location.reload).toHaveBeenCalledOnce()
  expect(location.assign.mock.calls).toEqual([['http://localhost/']])
  vi.unstubAllGlobals()
})
