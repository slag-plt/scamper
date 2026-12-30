import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { readStoredConfig, writeStoredConfig } from '../../../src/app/web/ide-config'
import { UnsavedEdits } from '../../../src/app/web/unsaved-edits'
import * as FS from '../../../src/fs'
import { fingerprint } from '../../../src/fs/fs'
import { initialize } from '../../../src/scamper'
import { SCRATCH, SCRATCH_PROJECT } from '../../stubs/file-server'
import { LiveServer } from '../../stubs/live-server'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { MockFileSystem } from '../../stubs/mock-file-system'

// Scamper in several tabs of one browser, which works with files on the server (#903),
// and not with files in the browser. The other tabs are what they leave in the browser.

vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../../src/app/web/components/ResultsPane.vue',
  () => import('../../stubs/MockResultsPane.vue'),
)
const session = vi.hoisted(() => ({
  isSignedIn: true,
  restart: vi.fn(),
  signOut: vi.fn(() => Promise.resolve({ error: null })),
}))
vi.mock('../../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: { signOut: session.signOut },
    methods: { password: true },
    user: session.isSignedIn ? { id: 'u1', name: 'Ada', email: 'ada@example.edu' } : null,
  }),
  usesServerFiles: () => session.isSignedIn,
  restart: session.restart,
}))

await initialize()

const REFUSED = 'Scamper is open in another tab'

let server: LiveServer
let locks: FakeLocks
let inBrowser: MockFileSystem
let unmount: () => void

function start() {
  FS.setBackend(session.isSignedIn
    ? FS.serverBackend(server.url, SCRATCH_PROJECT)
    : FS.localBackend(inBrowser))
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
}

const isReady = () =>
  vi.waitFor(() => {
    expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('none')
  })

beforeEach(async () => {
  installMemoryStorage()
  locks = FakeLocks.install()
  session.isSignedIn = true
  inBrowser = new MockFileSystem()
  server = await LiveServer.start()
  await server.put('lab.scm', '"lab"')
  await server.put('hw.scm', '"hw"')
})

afterEach(async () => {
  unmount()
  Connectivity.stop()
  await server.stop()
  session.restart.mockClear()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallMemoryStorage()
})

test('with files in the browser, only one tab can be open', async () => {
  session.isSignedIn = false
  const close = locks.hold('scamper-single-instance')
  start()
  await findByRole(document.body, 'dialog', { name: REFUSED })
  // Nothing goes on behind it, and it goes on by itself once the other tab is closed.
  await flushPromises()
  expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('')
  close()
  await isReady()
  expect(queryByRole(document.body, 'dialog')).toBeNull()
})

test('a page that comes back shows what another tab did meanwhile', async () => {
  session.isSignedIn = false
  await inBrowser.saveFile('lab.scm', '"old"')
  start()
  await isReady()
  getByRole(document.body, 'button', { name: 'Open lab.scm' }).click()
  const editor = getByRole<HTMLTextAreaElement>(
    document.body, 'textbox', { name: 'Source code' })
  await vi.waitFor(() => { expect(editor.value).toBe('"old"') })
  window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }))
  await flushPromises()
  await inBrowser.saveFile('lab.scm', '"new"')
  window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }))
  await vi.waitFor(() => { expect(editor.value).toBe('"new"') })
})

test('a page that comes back while another tab is open adds nothing to the history', async () => {
  session.isSignedIn = false
  await inBrowser.saveFile('lab.scm', '"old"')
  start()
  await isReady()
  getByRole(document.body, 'button', { name: 'Open lab.scm' }).click()
  await vi.waitFor(() => { expect(readStoredConfig()?.lastOpenedFilename).toBe('lab.scm') })
  window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }))
  await vi.waitFor(() => { expect(locks.names()).not.toContain('scamper-single-instance') })
  locks.hold('scamper-single-instance')
  const { history } = FS.getBackend()
  await history.record('lab.scm', '"new"', new Date(), { force: true })
  vi.useFakeTimers()
  window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }))
  await vi.advanceTimersByTimeAsync(10_000)
  vi.useRealTimers()
  expect(queryByRole(document.body, 'dialog', { name: 'You are using Scamper in another tab' }))
    .not.toBeNull()
  const { snapshots } = await history.index('lab.scm')
  expect(await history.read('lab.scm', snapshots[0].id)).toBe('"new"')
})

test('with files on the server, there can be several', async () => {
  locks.hold('scamper-single-instance')
  start()
  await isReady()
  expect(document.body.textContent).not.toContain(REFUSED)
})

test('the edits of an open tab are left to it, and those of a closed one saved', async () => {
  const open = new UnsavedEdits('u1', '1')
  open.hold()
  open.keep({ filename: 'lab.scm', contents: '"open"', seen: [fingerprint('"lab"')] })
  new UnsavedEdits('u1', '2')
    .keep({ filename: 'hw.scm', contents: '"closed"', seen: [fingerprint('"hw"')] })
  start()
  const dialog = await findByRole(document.body, 'dialog', { name: 'Your changes are saved' })
  expect(dialog.textContent).toContain('hw.scm')
  expect(await server.files()).toEqual({ 'lab.scm': '"lab"', 'hw.scm': '"closed"' })
  expect(new UnsavedEdits('u1').earlier().map(({ contents }) => contents)).toEqual(['"open"'])
})

test('what another tab remembers is not forgotten', async () => {
  start()
  await isReady()
  const stored = readStoredConfig()
  if (stored === null) throw new Error('Nothing is stored')
  writeStoredConfig({ ...stored, lastVersionAccessed: '999.0.0' })
  const project = `scamper.project.${SCRATCH}`
  localStorage.setItem(project, JSON.stringify({ recentFiles: ['hw.scm'] }))
  getByRole(document.body, 'button', { name: 'Open lab.scm' }).click()
  await vi.waitFor(() => {
    expect(readStoredConfig())
      .toMatchObject({ lastOpenedFilename: 'lab.scm', lastVersionAccessed: '999.0.0' })
    expect(JSON.parse(localStorage.getItem(project) ?? ''))
      .toMatchObject({ recentFiles: ['lab.scm', 'hw.scm'] })
  })
})

test('a page that comes back while it is still saving keeps its lock', async () => {
  start()
  await isReady()
  const held = () => locks.names().filter((name) => name.startsWith('scamper-unsaved:u1:'))
  expect(held()).toHaveLength(1)
  window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }))
  window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }))
  await flushPromises()
  expect(held()).toHaveLength(1)

  window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }))
  await vi.waitFor(() => { expect(held()).toEqual([]) })
  window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }))
  await flushPromises()
  expect(held()).toHaveLength(1)
})

describe('signing in or out goes for all tabs', () => {
  const change = () => window.dispatchEvent(
    new StorageEvent('storage', { key: 'scamper-account-changed', newValue: '1' }))

  /** Whether the browser would ask before it leaves the page. */
  function asksToLeave() {
    const leaving = new Event('beforeunload', { cancelable: true })
    window.dispatchEvent(leaving)
    return leaving.defaultPrevented
  }

  /** Has edits in the editor that the server does not get. */
  async function typeOffline() {
    getByRole(document.body, 'button', { name: 'Open lab.scm' }).click()
    const editor = getByRole<HTMLTextAreaElement>(
      document.body, 'textbox', { name: 'Source code' })
    await vi.waitFor(() => { expect(editor.value).toBe('"lab"') })
    await server.stop()
    fireEvent.input(editor, { target: { value: '"mine"' } })
    await vi.waitFor(() => { expect(asksToLeave()).toBe(true) })
  }

  test.each([['are kept', false], ['could not be kept', true]])(
    'this one asks first only if its edits %s', async (_, isAsking) => {
      start()
      await isReady()
      const keep = vi.spyOn(localStorage, 'setItem')
      if (isAsking) keep.mockImplementation(() => { throw new Error('full') })
      await typeOffline()
      change()
      expect(session.restart).toHaveBeenCalledOnce()
      expect(asksToLeave()).toBe(isAsking)
      keep.mockRestore()
    })

  test('asks about edits of another tab that are not saved', async () => {
    start()
    await isReady()
    const other = new UnsavedEdits('u1', '1')
    other.hold()
    other.keep({ filename: 'hw.scm', contents: '"new"', seen: [] })
    const signOut = async (answer: string) => {
      getByRole(document.body, 'button', { name: 'Sign out' }).click()
      const title = 'Sign out before everything is saved?'
      const dialog = await findByRole(document.body, 'dialog', { name: title })
      expect(dialog.textContent).toContain('hw.scm')
      getByRole(dialog, 'button', { name: answer }).click()
      await flushPromises()
    }
    await signOut('Cancel')
    expect(session.restart).not.toHaveBeenCalled()
    await signOut('Sign out')
    await vi.waitFor(() => { expect(session.restart).toHaveBeenCalledOnce() })
  })

  test('the others are not told if it did not work', async () => {
    session.signOut.mockRejectedValueOnce(new Error('offline'))
    start()
    await isReady()
    getByRole(document.body, 'button', { name: 'Sign out' }).click()
    await vi.waitFor(() => { expect(session.restart).toHaveBeenCalled() })
    expect(localStorage.getItem('scamper-account-changed')).toBeNull()
  })

  test('this one starts again when it is done in another', async () => {
    start()
    await isReady()
    window.dispatchEvent(new StorageEvent('storage', { key: 'scamper.config', newValue: '1' }))
    expect(session.restart).not.toHaveBeenCalled()
    change()
    expect(session.restart).toHaveBeenCalledOnce()
  })

  test('the others are told when it is done in this one', async () => {
    start()
    await isReady()
    getByRole(document.body, 'button', { name: 'Sign out' }).click()
    await vi.waitFor(() => { expect(session.restart).toHaveBeenCalled() })
    await flushPromises()
    expect(localStorage.getItem('scamper-account-changed')).not.toBeNull()
    expect(queryByRole(document.body, 'dialog')).toBeNull()
  })
})
