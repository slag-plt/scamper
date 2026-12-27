import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import * as Connectivity from '../../../src/app/web/connectivity'
import { readStoredConfig, writeStoredConfig } from '../../../src/app/web/ide-config'
import { projectInAddress, withLastProject } from '../../../src/app/web/page-project'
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
import { BASE_URL, SCRATCH, USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../../stubs/opfs'
import { Site } from '../../stubs/site'

// Which project a page opens as it starts (#903): on which side the files are (#357),
// and what the page's address and the browser say about it.

let site: Site
let sayAway: ReturnType<typeof vi.fn<() => void>>

beforeEach(() => {
  installMemoryStorage()
  installStorage()
  site = Site.install()
  sayAway = vi.fn()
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

/**
 * Loads the page at `address`.
 * @returns the id of the project that it opens, or null if the one in `address` is missing
 */
async function load(address: string): Promise<string | null | undefined> {
  window.history.replaceState(null, '', address)
  if (!(await initializeBackend(sayAway))) return null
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
    expect(getBackend().project?.name).toBe('lab')
  })

  test('the one that was used last if its address has none', async () => {
    const id = await make('lab')
    used('theirs', 'someone else')
    used(id, user ?? '')
    expect(await load('/')).toBe(id)
  })

  test('Scratch if that is not there any more', async () => {
    used(DELETED, user ?? '')
    expect(await load('/')).toBe(scratch)
  })

  test('none if the one in its address is not there', async () => {
    used(scratch, user ?? '')
    expect(await load(`/?project=${DELETED}`)).toBeNull()
    expect(projectInAddress()).toBe(DELETED)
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
})

test('a project in the browser is not shown to an account', async () => {
  const id = await inBrowser('lab')
  expect(await load(`/?project=${id}`)).toBeNull()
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
    ['about the projects', (url: string) => url.includes('/projects')],
  ])('a page for a project of an account waits if it does not answer %s', async (_, isAway) => {
    const project = await inAccount('lab')
    expect(await loadLate(`/?project=${project}`, isAway))
      .toEqual({ id: project, before: `?project=${project}` })
  })

  test('so does any page once it knows that someone is signed in', async () => {
    const { id } = await loadLate('/', (url) => url.endsWith('/projects'))
    expect(id).toBe(SCRATCH)
  })

  /** Loads a page that asks the server a second time, and does not wait for it then. */
  async function loadTwice(address: string) {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout'] })
    const loading = load(address)
    await vi.advanceTimersByTimeAsync(500)
    const id = await loading
    expect(sayAway).not.toHaveBeenCalled()
    return id
  }

  test('one for the browser\'s files asks twice, and then opens them', async () => {
    const id = await inBrowser('lab')
    for (const [address, project, times] of [
      [`/?project=${id}`, id, 2], ['/', 'scratch', 2], ['/?project=scratch', 'scratch', 1],
    ] as const) {
      const asked: string[] = []
      site.isAway = (url) => asked.push(url) > 0
      expect(await loadTwice(address)).toBe(project)
      expect([asked.length, usesServerFiles()]).toEqual([times, false])
    }
  })

  test.each(['/config.json', '/auth/methods', '/get-session'])(
    'one request to %s that gets lost does not lead to other files', async (part) => {
      const asked: string[] = []
      site.isAway = (url) => url.endsWith(part) && asked.push(url) === 1
      expect(await loadTwice('/')).toBe(SCRATCH)
      expect([asked.length, usesServerFiles(), getAccount()]).toEqual([2, true, USER])
    })

  test('a page says that it waits if the server goes away only after that', async () => {
    const asked: string[] = []
    const { id } = await loadLate('/', (url) =>
      url.endsWith('/projects') || (url.endsWith('/config.json') && asked.push(url) === 1))
    expect(id).toBe(SCRATCH)
  })

  test('it still knows that someone is signed in when nothing answers any more', async () => {
    let isOver = false
    const { id } = await loadLate('/', (url) => isOver || (isOver = url.endsWith('/projects')))
    expect(id).toBe(SCRATCH)
  })

  test('nor does one with no storage of its own go on with nothing', async () => {
    const project = await inAccount('lab')
    uninstallStorage()
    expect((await loadLate(`/?project=${project}`, () => true)).id).toBe(project)
    installStorage()
  })

  test('it is missing for whoever is signed out by the time that it is back', async () => {
    const project = await inAccount('lab')
    const late = loadLate(`/?project=${project}`, () => true)
    site.user = null
    expect((await late).id).toBeNull()
  })

  // Which is where the page that waits offers to go.
  test.each(['/config.json', '/auth/methods', '/get-session', '/projects'])(
    'the browser\'s Scratch opens if there is no answer from %s', async (part) => {
      // As someone who is signed in has it from an earlier try.
      setAccount(USER)
      site.isAway = (url) => url.includes(part)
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
        site.isAway = (url) => url.includes(part)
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
