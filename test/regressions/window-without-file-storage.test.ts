import { findByRole, getByRole, queryByRole } from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import ProjectsApp from '../../src/app/projects/ProjectsApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import { setAccount } from '../../src/fs/account'
import { says } from '../apps/page'
import { SCRATCH, USER } from '../stubs/file-server'
import { FakeLocks } from '../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../stubs/opfs'
import { Site } from '../stubs/site'

// Regression for issue #915: in a window whose browser gives pages no files of their own,
// as in some private ones, Scamper has to say so in words a student understands, and lead
// whoever has an account to their files on the server.

const { mountIde } = vi.hoisted(() => ({ mountIde: vi.fn() }))
vi.mock('../../src/app/web/components/IdeApp.vue', () => ({ default: {} }))
vi.mock('../../src/scamper', () => ({ initialize: () => Promise.resolve() }))
vi.mock('vue', async (original) => ({
  ...await original<object>(),
  createApp: () => ({ mount: mountIde }),
}))

const WHY =
  'Scamper cannot keep files in this browser, as in some private windows. Please open it in ' +
  'an ordinary window or in another browser.'

let site: Site
let unmount: (() => void) | undefined

/** Has the browser refuse the files as one of them does, in its own words. */
function refuseStorage(name = 'UnknownError', message = 'an unknown transient reason') {
  Object.defineProperty(navigator, 'storage', {
    value: { getDirectory: () => Promise.reject(new DOMException(message, name)) },
    configurable: true,
  })
}

beforeEach(() => {
  installMemoryStorage()
  FakeLocks.install()
  site = Site.install()
  site.user = null
  mountIde.mockClear()
  vi.spyOn(console, 'warn').mockReturnValue()
  document.body.innerHTML = '<div id="app"></div>'
})

afterEach(() => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/')
  vi.useRealTimers()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallStorage()
  uninstallMemoryStorage()
})

const text = () => document.body.textContent.replace(/\s+/g, ' ').trim()
const linkOnPage = () => document.querySelector('a')?.getAttribute('href') ?? null

describe('the IDE', () => {
  /** Loads the page of the IDE at `address`, anew each time. */
  async function load(address = '/') {
    vi.resetModules()
    window.history.replaceState(null, '', address)
    try {
      await import('../../src/app/web/ide')
    } finally {
      const { stop } = await import('../../src/app/web/connectivity')
      stop()
    }
  }

  /** Waits for the question whether to work without saving. @returns its button */
  const workWithoutSaving = () =>
    findByRole(document.body, 'button', { name: 'Work without saving' })

  test.each([
    ['a private window in Safari', () => { refuseStorage() }],
    ['one in Firefox, or a setting', () => { refuseStorage('SecurityError', 'Security error') }],
    ['a page that is not secure', () => { uninstallStorage() }],
  ])('asks before it starts with files that are only in the page: %s', async (_, refuse) => {
    refuse()
    site.hasServer = false
    const loading = load()
    const button = await workWithoutSaving()
    expect(text()).toBe(`${WHY} Work without saving`)
    expect(linkOnPage()).toBeNull()
    await flushPromises()
    expect(mountIde).not.toHaveBeenCalled()

    button.click()
    await loading
    expect(mountIde).toHaveBeenCalledOnce()
    expect(text()).toBe('')
    const { getBackend } = await import('../../src/fs')
    const { fs, history, isInMemory, project } = getBackend()
    expect(isInMemory).toBe(true)
    // So nothing offers other projects, or sharing.
    expect(project).toBeUndefined()
    await fs.saveFile('a.scm', '1')
    await history.record('a.scm', '1', new Date(), { force: true })
    expect((await history.index('a.scm')).snapshots).toHaveLength(1)
  })

  test.each([
    ['/', 'projects.html'],
    ['/?project=lab', 'projects.html?missing=lab'],
    // Which is no project of an account, and would be called deleted there.
    ['/?project=scratch', 'projects.html'],
  ])('leads from %s to where one can sign in', async (address, to) => {
    refuseStorage()
    const loading = load(address)
    const button = await workWithoutSaving()
    expect(text())
      .toBe(`${WHY} Sign in to work with the files in your account · Work without saving`)
    expect(linkOnPage()).toBe(to)
    button.click()
    await loading
  })

  test.each(['/', '/?project=scratch'])('waits at %s for a server that is away', async (address) => {
    vi.useFakeTimers({ toFake: ['setTimeout'] })
    refuseStorage()
    site.user = USER
    site.isAway = () => true
    const loading = load(address)
    // So that a failure is one of this test.
    loading.catch(() => undefined)
    await vi.waitFor(() => { expect(text()).toContain('It keeps trying.') })
    // Nor does it offer the files in this browser.
    expect(linkOnPage()).toBeNull()
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await loading
    expect(mountIde).toHaveBeenCalledOnce()
  })

  test('still offers the files in this browser then, where it can have some', async () => {
    vi.useFakeTimers({ toFake: ['setTimeout'] })
    installStorage()
    site.user = USER
    site.isAway = (url) => url.endsWith('/projects')
    const loading = load()
    await vi.waitFor(() => { expect(linkOnPage()).toContain('?project=scratch') })
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await loading
    expect(window.location.search).toBe(`?project=${SCRATCH}`)
  })
})

describe('the list of projects', () => {
  function openPage(query = '') {
    window.history.replaceState(null, '', `/projects.html${query}`)
    const page = mount(ProjectsApp, { attachTo: document.body })
    unmount = () => { page.unmount() }
  }

  const signInDialog = () =>
    findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })

  async function decline() {
    getByRole(await signInDialog(), 'button', { name: 'Not now' }).click()
    await flushPromises()
  }

  test('says why it is empty, and asks to sign in, but only once', async () => {
    refuseStorage()
    openPage()
    expect((await signInDialog()).textContent)
      .toContain('Sign in to work with the projects in your account.')
    await decline()
    await says(WHY)
    // The browser's own reason is for whoever looks into it.
    expect(text()).not.toContain('transient')
    expect(console.warn).toHaveBeenCalledWith(expect.objectContaining({
      cause: expect.objectContaining({ message: 'an unknown transient reason' }) as unknown,
    }))
    window.dispatchEvent(new Event('focus'))
    await flushPromises()
    expect(queryByRole(document.body, 'dialog')).toBeNull()
  })

  test('waits for a server that is away, and offers nothing instead', async () => {
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    refuseStorage()
    site.user = USER
    site.isAway = () => true
    openPage()
    await says('Scamper keeps trying.')
    await flushPromises()
    expect(queryByRole(document.body, 'button', { name: /in this browser instead/ })).toBeNull()
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await findByRole(document.body, 'table')
  })

  test('only says so if the files are out of reach for a moment', async () => {
    installStorage()
    openPage()
    await findByRole(document.body, 'table')
    refuseStorage()
    window.dispatchEvent(new Event('focus'))
    await says('Scamper cannot list your projects.')
    await says('an unknown transient reason')
    expect(queryByRole(document.body, 'dialog')).toBeNull()
  })

  test.each([
    ['?join=token', 'Sign in to open the project', 'Someone shares a project with you. Sign in'],
    ['?lab=token', 'Sign in to start the lab.', 'This is a link to a lab. Sign in'],
  ])('still says what the link %s is for once one declines', async (query, asked, said) => {
    refuseStorage()
    openPage(query)
    expect((await signInDialog()).textContent).toContain(asked)
    await decline()
    await says(said)
    await says(WHY)
  })
})
