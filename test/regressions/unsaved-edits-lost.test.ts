import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByLabelText, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import { UnsavedEdits } from '../../src/app/web/unsaved-edits'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import { SCRATCH, SCRATCH_PROJECT, USER } from '../stubs/file-server'
import { LiveServer } from '../stubs/live-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'
import { MockFileSystem } from '../stubs/mock-file-system'

// Regression for issue #363: edits that had not reached the server were only in
// the editor, so a page that closed or reloaded before then lost them.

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

const session = vi.hoisted((): { user: string | null } => ({ user: 'ada' }))
const { restart } = vi.hoisted(() => ({ restart: vi.fn() }))
vi.mock('../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: { signIn: { email: () => Promise.resolve({ error: null }) } },
    methods: { password: true },
    user: session.user === null
      ? null
      : { id: session.user, name: session.user, email: `${session.user}@example.edu` },
  }),
  usesServerFiles: () => session.user !== null,
  restart,
}))

await initialize()

let server: LiveServer
let leave = () => { /* no page is open */ }

beforeEach(async () => {
  installMemoryStorage()
  server = await LiveServer.start()
  await fill((name, contents) => server.put(name, contents))
})

afterEach(async () => {
  leave()
  await server.stop()
  vi.unstubAllGlobals()
  uninstallMemoryStorage()
})

/** Makes lab.scm and other.scm. */
async function fill(save: (name: string, contents: string) => Promise<void>) {
  await save('lab.scm', 'lab')
  await save('other.scm', 'other')
}

/** The files of someone else, or of nobody. */
async function files() {
  const fs = new MockFileSystem()
  await fill((name, contents) => fs.saveFile(name, contents))
  return fs
}

/** Opens Scamper, signed in as `user`, after closing it if it is open. */
async function visit(user: string | null = 'ada', theirs?: MockFileSystem) {
  leave()
  session.user = user
  FS.setBackend(theirs ? FS.localBackend(theirs) : FS.serverBackend(server.url, SCRATCH_PROJECT))
  const ide = mount(IdeApp, { attachTo: document.body })
  leave = () => {
    ide.unmount()
    // A new page starts with a new connection and without the old dialogs.
    Connectivity.stop()
    vi.restoreAllMocks()
    dialogs()
    document.body.innerHTML = ''
    leave = () => { /* already gone */ }
  }
  await vi.waitFor(() => {
    expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('none')
  })
}

const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })

function type(text: string, into = editor()) {
  fireEvent.input(into, { target: { value: text } })
}

async function click(name: string, role: 'button' | 'menuitem' = 'button') {
  getByRole(document.body, role, { name }).click()
  await flushPromises()
}

/** The button that closes a dialog and does nothing else. */
const CLOSES = /^(OK|Close)$/

/** Closes the dialogs on screen, and returns what they said. */
async function read(): Promise<string[]> {
  const said: string[] = []
  for (;;) {
    const dialog = queryByRole(document.body, 'dialog')
    if (dialog === null) return said
    said.push(dialog.textContent)
    getByRole(dialog, 'button', { name: CLOSES }).click()
    await flushPromises()
  }
}

/** Drops the dialogs that are still waiting. */
function dialogs() {
  for (let i = 0; i < 5; i++) queryByRole(document.body, 'button', { name: CLOSES })?.click()
}

/** Saves as the IDE does when its page is hidden or closes. */
async function hidePage() {
  window.dispatchEvent(new Event('pagehide'))
  await flushPromises()
}

async function open(filename: string, contents: string) {
  await click(`Open ${filename}`)
  await vi.waitFor(() => { expect(editor().value).toBe(contents) })
  // Until then, the IDE does not take another file.
  await vi.waitFor(() => {
    expect(document.querySelector(`[data-file="${filename}"] .selected`)).not.toBeNull()
  })
}

/** @returns what brings the network back, of which only a heartbeat tells the page */
async function goOffline() {
  const plugIn = await server.unplug()
  Connectivity.reportUnreachable()
  return async () => {
    await plugIn()
    Connectivity.start(server.url)
    expect(await Connectivity.checkNow()).toBe('online')
  }
}

/** Types `text` in lab.scm without a network, and @returns what brings that back. */
async function editOffline(text: string, before = 'lab') {
  await open('lab.scm', before)
  const goOnline = await goOffline()
  type(text)
  await hidePage()
  return goOnline
}

/**
 * Has the server store no edits, also when it tries again.
 * @returns what ends that, as leaving the page does too
 */
function refuse() {
  vi.spyOn(console, 'error').mockReturnValue()
  const save = vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('away'))
  return () => { save.mockRestore() }
}

const isStored = (expected: Record<string, string>) =>
  vi.waitFor(async () => { expect(await server.files()).toMatchObject(expected) },
    { timeout: 5000 })

/** @returns the texts that this browser keeps */
const kept = () => new UnsavedEdits('ada').earlier().map(({ contents }) => contents)

const COPY = 'lab (from this browser).scm'

const saved = 'Scamper saved the changes to lab.scm that were still in this browser.'

test('edits made offline are saved the next time', async () => {
  await visit()
  const goOnline = await editOffline('lab, edited')
  leave()
  await goOnline()
  expect(await server.files()).toMatchObject({ 'lab.scm': 'lab' })

  await visit()
  expect(await server.files()).toMatchObject({ 'lab.scm': 'lab, edited' })
  expect(await read()).toEqual([expect.stringContaining(saved)])

  await visit()
  expect(await read()).toEqual([])
})

test('edits to a file that was changed elsewhere meanwhile go to a copy', async () => {
  await visit()
  const goOnline = await editOffline('lab, edited')
  leave()
  await goOnline()
  await server.put('lab.scm', 'theirs')

  await visit()
  expect(await server.files()).toMatchObject({ 'lab.scm': 'theirs', [COPY]: 'lab, edited' })
  expect(await read()).toEqual([expect.stringContaining('Changed in two places')])
  getByRole(document.body, 'button', { name: `Open ${COPY}` })
})

test('edits saved after reconnecting are not mentioned', async () => {
  await visit()
  const goOnline = await editOffline('lab, edited')
  await goOnline()
  await isStored({ 'lab.scm': 'lab, edited' })
  expect(await read()).toEqual([])

  leave()
  await server.put('lab.scm', 'changed on another computer')
  await visit()
  expect(await server.files())
    .toEqual({ 'lab.scm': 'changed on another computer', 'other.scm': 'other' })
  expect(await read()).toEqual([])
})

/** Ends the session, and types `text` just as the dialog takes the editor's place. */
async function endSession(text: string) {
  const typingIn = editor()
  server.user = 'signedOut'
  const dialog = await findByRole(document.body, 'dialog', { name: /Sign in/ })
  expect(dialog.textContent).toContain('kept in this browser')
  type(text, typingIn)
}

test('edits from after the session ended wait for the same account', async () => {
  await visit()
  await open('lab.scm', 'lab')
  await endSession('lab, edited')
  await hidePage()

  await visit(null, new MockFileSystem())
  expect(await read()).toEqual([])
  const others = await files()
  await visit('grace', others)
  expect(await read()).toEqual([])
  expect(await others.loadFile('lab.scm')).toBe('lab')

  server.user = { id: USER, name: USER }
  await visit('ada')
  expect(await server.files()).toMatchObject({ 'lab.scm': 'lab, edited' })
  expect(await read()).toEqual([expect.stringContaining(saved)])
})

/** @returns whether the browser would ask before the page goes away */
function unload(): boolean {
  const event = new Event('beforeunload', { cancelable: true })
  window.dispatchEvent(event)
  return event.defaultPrevented
}

/**
 * Signs in with the dialog on screen.
 * @returns whether the browser would ask before the page reloads
 */
async function signIn(email: string): Promise<boolean> {
  let asks = false
  restart.mockReset().mockImplementationOnce(() => { asks = unload() })
  const dialog = getByRole(document.body, 'dialog')
  fireEvent.input(getByLabelText(dialog, 'Email'), { target: { value: email } })
  fireEvent.input(getByLabelText(dialog, 'Password'), { target: { value: 'secret' } })
  getByRole(dialog, 'button', { name: 'Sign in' }).click()
  await flushPromises()
  expect(restart).toHaveBeenCalled()
  return asks
}

// The page reloads then, and the account it saves to is someone else's by now.
test('signing in as someone else does not give them the open file', async () => {
  await visit()
  await open('lab.scm', 'lab')
  await endSession('lab, edited')
  await hidePage()
  expect(unload()).toBe(true)

  server.user = { id: 'grace', name: 'grace' }
  expect(await signIn('grace@example.edu')).toBe(false)
  await hidePage()
  expect(await server.files()).toMatchObject({ 'lab.scm': 'lab' })

  server.user = { id: USER, name: USER }
  await visit('ada')
  expect(await server.files()).toMatchObject({ 'lab.scm': 'lab, edited' })
})

test.each([
  ['saving the first', () => {
    const send = vi.spyOn(WebSocket.prototype, 'send').mockReturnValue()
    return () => { send.mockRestore() }
  }],
  ['loading the other', () => {
    const real = fetch
    vi.stubGlobal('fetch', (...args: Parameters<typeof fetch>) =>
      args[1]?.method === 'POST' ? new Promise(() => undefined) : real(...args))
    return () => { vi.stubGlobal('fetch', real) }
  }],
])('what is typed while another file opens is kept, if %s hangs', async (_, hang) => {
  await visit()
  await open('lab.scm', 'lab')
  type('lab, edited')
  const goOn = hang()
  await click('Open other.scm')
  type('lab, edited more')
  await hidePage()

  leave()
  goOn()
  await visit()
  await isStored({ 'lab.scm': 'lab, edited more' })
})

/** Has the server take a while to store the next edits. */
function storeSlowly() {
  const { documentStore } = server.stores
  const save = documentStore.save.bind(documentStore)
  vi.spyOn(documentStore, 'save').mockImplementationOnce(async (...args) => {
    await new Promise((resolve) => setTimeout(resolve, 100))
    return save(...args)
  })
}

test('what is typed while a save runs is kept when the page closes', async () => {
  await visit()
  await open('lab.scm', 'lab')
  storeSlowly()
  type('lab, edited')
  await hidePage()
  type('lab, edited more')
  await hidePage()

  await visit()
  await isStored({ 'lab.scm': 'lab, edited more' })
  expect(Object.keys(await server.files())).not.toContain(COPY)
})

test('a save that worked as the page closed is not mentioned', async () => {
  await visit()
  await open('lab.scm', 'lab')
  storeSlowly()
  type('lab, edited')
  await hidePage()
  leave()
  await isStored({ 'lab.scm': 'lab, edited' })

  await visit()
  expect(await read()).toEqual([])
  expect(Object.keys(await server.files())).not.toContain(COPY)
})

test('edits that the student gave up on do not come back', async () => {
  await visit()
  const goOnline = await editOffline('lab, edited')
  await click('File', 'menuitem')
  await click('Close File', 'menuitem')
  await click('Close and lose changes')
  await goOnline()

  await visit()
  expect(await server.files()).toMatchObject({ 'lab.scm': 'lab' })
  expect(await read()).toEqual([])
})

test('edits wait for the connection, and are not replaced by new ones', async () => {
  await visit()
  const goOnline = await editOffline('lab, edited')

  await visit()
  expect(await read()).toEqual([expect.stringContaining('Scamper is offline')])
  await goOnline()
  await isStored({ 'lab.scm': 'lab, edited' })
  await vi.waitFor(async () => {
    expect(await read()).toEqual([expect.stringContaining(saved)])
  })
})

// The editor has other line breaks than a file from Windows, which looked as if
// someone else had changed it (#902).
test('edits to a file from Windows are saved to it, even while it is open', async () => {
  await server.put('lab.scm', 'one\r\ntwo\r\n')
  await visit()
  let goOnline = await editOffline('one, edited\ntwo\n', 'one\ntwo\n')
  leave()
  await goOnline()
  const allow = refuse()
  await visit()
  await read()
  allow()
  // The server stores it again after a while, and this can be before that or after.
  await click('Open lab.scm')
  await vi.waitFor(() => { expect(editor().value).toBe('one, edited\ntwo\n') })
  goOnline = await goOffline()
  await goOnline()
  await isStored({ 'lab.scm': 'one, edited\ntwo\n' })
  await vi.waitFor(() => { expect(kept()).toEqual([]) }, { timeout: 5000 })
  expect(Object.keys(await server.files())).not.toContain(COPY)
})

test('edits that the server refuses are named, and kept', async () => {
  await visit()
  let goOnline = await editOffline('lab, edited')
  leave()
  await goOnline()
  refuse()
  await visit()
  const [message, ...others] = await read()
  expect(message).toContain('Could not save the changes to lab.scm')
  expect(others).toEqual([])
  // New edits to the same file are apart from those.
  goOnline = await editOffline('something else', 'lab, edited')
  expect(kept()).toEqual(['lab, edited', 'something else'])
  leave()
  await goOnline()

  await visit()
  await isStored({ 'lab.scm': 'something else' })
  expect(kept()).toEqual([])
  const { history } = server.stores
  const { snapshots } = await history.index(SCRATCH, 'lab.scm')
  expect(await Promise.all(snapshots.map(({ id }) => history.read(SCRATCH, 'lab.scm', id))))
    .toContain('lab, edited')
})

test('nothing is kept of files that are in this browser anyway', async () => {
  const fs = await files()
  await visit(null, fs)
  await click('Open lab.scm')
  vi.spyOn(fs, 'saveFile').mockRejectedValue(new Error('No room.'))
  type('lab, edited')
  await hidePage()
  const keys = Array.from({ length: localStorage.length }, (_, i) => localStorage.key(i))
  expect(keys.filter((key) => key?.includes('unsaved'))).toEqual([])

  // So signing in has to ask, since it reloads the page.
  await read()
  await click('Sign in to save your files')
  expect(await signIn('ada@example.edu')).toBe(true)
})
