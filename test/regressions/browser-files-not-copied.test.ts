import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import { readStoredConfig } from '../../src/app/web/ide-config'
import * as FS from '../../src/fs'
import { BrowserProjects } from '../../src/fs/browser-projects'
import { ServerFileSystem } from '../../src/fs/server'
import { ServerProjects } from '../../src/fs/server-projects'
import { memoryStores } from '../../server/src/store'
import { answer, BASE_URL, SCRATCH, USER } from '../stubs/file-server'
import { installMemoryStorage } from '../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../stubs/opfs'
import { initialize } from '../../src/scamper'

// Regression for issue #889: the first sign-in offers to copy the browser's
// files into the account. A picture among them stopped that where it stood, and
// the offer never came back.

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
    user: { id: 'u1', name: 'Ada', email: 'ada@example.edu' },
  }),
  usesServerFiles: () => true,
  restart: vi.fn(),
}))

await initialize()

const PICTURE = new Uint8Array([0x89, 0x50, 0xff, 0x00])

let stores: ReturnType<typeof memoryStores>
/** Answers the save of a file in the server's place, if it returns something. */
let refuse: (filename: string) => Response | Promise<never> | undefined
const tooLarge = (name: string) =>
  name === 'photo.png' ? new Response(null, { status: 413 }) : undefined
const noRoom = (name: string) =>
  name === 'photo.png'
    ? Response.json({ error: 'There is no room.' }, { status: 413 })
    : undefined
const cutOff = (name: string) =>
  name === 'photo.png' ? Promise.reject(new TypeError('Failed to fetch')) : undefined
let unmount: () => void

beforeEach(async () => {
  installMemoryStorage()
  stores = memoryStores()
  await stores.projects.scratchOf(USER)
  refuse = () => undefined
  vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
    (init?.method === 'PUT' ? refuse(input.split('/').pop() ?? '') : undefined) ??
    answer(stores, input, init))
  installStorage()
  const { fs: browser } = await new BrowserProjects().openScratch()
  await browser.saveFile('a.scm', 'a')
  await browser.saveBytes('photo.png', PICTURE)
  await browser.saveFile('z.scm', 'z')
})

afterEach(() => {
  unmount()
  Connectivity.stop()
  uninstallStorage()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
})

/** Loads the page, signed in. */
async function loadPage() {
  FS.setBackend(await new ServerProjects(BASE_URL).openScratch())
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()
}

const OFFER = 'Copy your files into your account?'
const dialog = (name: string) => queryByRole(document.body, 'dialog', { name })

async function click(name: string) {
  getByRole(document.body, 'button', { name }).click()
  await flushPromises()
}

/** Accepts the offer, and waits until the copy is over: a message, or none is needed. */
async function copyAll() {
  await click('Copy')
  await vi.waitFor(() => {
    expect(dialog(OFFER)).toBeNull()
    const isDone = readStoredConfig()?.localFilesOffered === true
    expect(isDone || queryByRole(document.body, 'dialog') !== null).toBe(true)
  })
}

async function inAccount(): Promise<Record<string, string>> {
  const names = (await stores.files.list(SCRATCH)).map((file) => file.name).sort()
  return Object.fromEntries(await Promise.all(names.map(async (name) =>
    [name, new TextDecoder().decode((await stores.files.read(SCRATCH, name)) ?? undefined)] as const)))
}

test('a picture is copied, and so are the files after it', async () => {
  await loadPage()
  expect(dialog(OFFER)?.textContent).toContain('You have 3 files saved in this browser')
  await copyAll()
  expect(Object.keys(await inAccount())).toEqual(['a.scm', 'photo.png', 'z.scm'])
  expect(await stores.files.read(SCRATCH, 'photo.png')).toEqual(PICTURE)
  expect(queryByRole(document.body, 'dialog')).toBeNull()
})

test('a file that is refused says why, as the server does', async () => {
  refuse = noRoom
  await loadPage()
  await copyAll()
  expect(dialog('Some files were not copied')?.textContent)
    .toContain('photo.png: There is no room.')
  await click('OK')
})

test('a file that is refused is named, and does not stop the others', async () => {
  refuse = tooLarge
  await loadPage()
  await copyAll()
  expect(await inAccount()).toEqual({ 'a.scm': 'a', 'z.scm': 'z' })
  const message = dialog('Some files were not copied')?.textContent
  expect(message).toContain('photo.png: The file is too large for the server.')
  expect(message).toContain('still in this browser')
  await click('OK')

  // Trying it again would not help.
  unmount()
  await loadPage()
  expect(dialog(OFFER)).toBeNull()
})

test('the copy is offered again after the connection was lost', async () => {
  await stores.files.write(SCRATCH, 'a.scm', new TextEncoder().encode('from class'))
  refuse = cutOff
  await loadPage()
  await copyAll()
  expect(await inAccount())
    .toEqual({ 'a.scm': 'from class', 'a (from this browser).scm': 'a' })
  expect(dialog('Scamper is offline')).not.toBeNull()
  await click('OK')
  // What did arrive is there to open.
  getByRole(document.body, 'button', { name: 'Open a (from this browser).scm' })

  refuse = () => undefined
  unmount()
  document.body.innerHTML = ''
  await loadPage()
  await copyAll()
  // What arrived the first time does not arrive twice.
  expect(Object.keys(await inAccount()))
    .toEqual(['a (from this browser).scm', 'a.scm', 'photo.png', 'z.scm'])
  expect((await inAccount())['a.scm']).toBe('from class')
  // Nobody has said yet where that one went.
  expect(dialog('Some copies were renamed')?.textContent)
    .toContain('a.scm -> a (from this browser).scm')
  await click('OK')

  unmount()
  await loadPage()
  expect(dialog(OFFER)).toBeNull()
})

test('a file made in the account while the copy runs is not replaced', async () => {
  refuse = (name) => {
    if (name === 'photo.png') {
      void stores.files.write(SCRATCH, 'z.scm', new TextEncoder().encode('from home'))
    }
    return undefined
  }
  await loadPage()
  await copyAll()
  const account = await inAccount()
  expect(account['z.scm']).toBe('from home')
  expect(account['z (from this browser).scm']).toBe('z')
  await click('OK')
})

test('a file that is refused is named even if the files cannot be listed then', async () => {
  refuse = (name) => {
    if (name === 'z.scm') {
      vi.spyOn(ServerFileSystem.prototype, 'getFileList')
        .mockRejectedValueOnce(new Error('500'))
    }
    return tooLarge(name)
  }
  await loadPage()
  await copyAll()
  expect(dialog('Some files were not copied')?.textContent).toContain('photo.png')
  await click('OK')
})

// Uploads are refused in the same way, and that used to take the whole IDE.
test('an upload that is refused says why in a message one can close', async () => {
  refuse = tooLarge
  await loadPage()
  await click('Not now')
  fireEvent.drop(getByRole(document.body, 'button', { name: 'Create file' }), {
    dataTransfer: { types: ['Files'], files: [new File([PICTURE], 'photo.png')] },
  })
  await vi.waitFor(() => {
    expect(dialog('Could not upload photo.png')?.textContent)
      .toContain('The file is too large for the server.')
  })
  await click('OK')
  expect(queryByRole(document.body, 'dialog')).toBeNull()
})

test('saying no is remembered', async () => {
  await loadPage()
  await click('Not now')
  unmount()
  await loadPage()
  expect(dialog(OFFER)).toBeNull()
  expect(await inAccount()).toEqual({})
})
