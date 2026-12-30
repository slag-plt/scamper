import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import { activeModal, dismissModal } from '../../src/app/web/composables/use-modals'
import { UnsavedEdits } from '../../src/app/web/unsaved-edits'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import { SCRATCH, SCRATCH_PROJECT, USER } from '../stubs/file-server'
import { LiveServer } from '../stubs/live-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'
import { mockEditorHandle } from '../stubs/mock-editor-handle'

// #954: a request that nobody asked for failed while someone was typing, and the message
// "Scamper is offline" took the keyboard from them. What that does to the keyboard is in
// message-while-typing.browser.test.ts, since jsdom has no dialogs.

vi.mock('../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))
vi.mock(
  '../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../src/app/web/components/ResultsPane.vue',
  () => import('../stubs/MockResultsPane.vue'),
)
vi.mock('../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: {},
    methods: { password: true },
    user: { id: USER, name: 'Ada', email: 'ada@example.edu' },
  }),
  usesServerFiles: () => true,
  restart: vi.fn(),
}))

await initialize()

const lab = { projectId: SCRATCH, name: 'lab.scm' }
let server: LiveServer
let unmount: () => void

const button = (name: string) => findByRole(document.body, 'button', { name })
const message = () => queryByRole(document.body, 'dialog')
const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })
const isOffline = () => document.querySelector('.account-offline') !== null

/**
 * Has requests fail, though what is live goes on.
 * @param answered the end of the address of one that does not
 * @returns what ends that
 */
function cutOff(answered?: string) {
  const real = globalThis.fetch
  vi.stubGlobal('fetch', (url: string, init?: RequestInit) =>
    answered !== undefined && url.endsWith(answered)
      ? real(url, init)
      : Promise.reject(new TypeError('Failed to fetch')))
  return () => {
    vi.stubGlobal('fetch', real)
    Connectivity.start(server.url)
  }
}

beforeEach(async () => {
  installMemoryStorage()
  server = await LiveServer.start()
  await server.put('lab.scm', 'one')
  await server.put('other.scm', 'other')
  FS.setBackend(FS.serverBackend(server.url, SCRATCH_PROJECT))
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  ;(await button('Open lab.scm')).click()
  await vi.waitFor(() => { expect(editor().value).toBe('one') })
  await flushPromises()
})

afterEach(async () => {
  while (activeModal.value !== null) dismissModal()
  unmount()
  Connectivity.stop()
  await server.stop()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

describe('without the network, the open file takes no message', () => {
  test('when it is given another name somewhere else', async () => {
    const plugIn = cutOff()
    await server.stores.documents.rename(lab, 'lab.txt')
    await vi.waitFor(() => { expect(isOffline()).toBe(true) })
    await flushPromises()
    expect(message()).toBeNull()

    fireEvent.input(editor(), { target: { value: 'one, two' } })
    await vi.waitFor(async () => {
      expect(await server.files()).toMatchObject({ 'lab.txt': 'one, two' })
    })

    // Which has yet to open it again, since a text is not coloured as a program.
    const isScamper = () => mockEditorHandle.adapter?.status().isScamper
    expect(isScamper()).toBe(true)
    plugIn()
    await vi.waitFor(() => { expect(isScamper()).toBe(false) })
  })

  test('when it is replaced somewhere else, and it is opened again afterwards', async () => {
    const plugIn = cutOff()
    await server.stores.documents.write(lab, new Uint8Array([0x61, 0xff]))
    await vi.waitFor(() => { expect(isOffline()).toBe(true) })
    await flushPromises()
    expect(message()).toBeNull()

    plugIn()
    await vi.waitFor(() => { expect(editor().value).toBe('a\uFFFD') })
  })

  test('when edits from an earlier visit cannot be saved once it seems to be back', async () => {
    Connectivity.reportUnreachable()
    new UnsavedEdits(USER, '1').keep({ filename: 'other.scm', contents: 'mine', seen: [] })
    const plugIn = cutOff('/health')
    const failed = vi.spyOn(Connectivity, 'reportUnreachable')
    Connectivity.start(server.url)
    await vi.waitFor(() => { expect(failed).toHaveBeenCalled() })
    await flushPromises()
    expect(message()).toBeNull()

    plugIn()
    expect((await findByRole(document.body, 'dialog')).textContent).toContain('in two places')
  })
})

describe('without the network, opening another file takes one', () => {
  const openOther = async () => { (await button('Open other.scm')).click() }
  const isTold = async () => {
    const { textContent } = await findByRole(document.body, 'dialog')
    expect(textContent).toContain('Scamper is offline')
  }

  test('if it cannot be loaded', async () => {
    cutOff()
    await openOther()
    await isTold()
  })

  test('if the open one cannot be saved, and something else found out why', async () => {
    await server.stop()
    fireEvent.input(editor(), { target: { value: 'one, two' } })
    await openOther()
    Connectivity.reportUnreachable()
    await isTold()
  })
})
