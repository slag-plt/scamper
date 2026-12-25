import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByLabelText, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import * as FS from '../../src/fs'
import { NotSignedInError } from '../../src/fs/session'
import { ServerUnreachableError } from '../../src/fs/unreachable'
import { MockFileSystem } from '../stubs/mock-file-system'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'
import { initialize } from '../../src/scamper'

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

let fs: MockFileSystem
let leave = () => { /* no page is open */ }

beforeEach(async () => {
  installMemoryStorage()
  session.user = 'ada'
  fs = await account()
})

afterEach(() => {
  leave()
  vi.unstubAllGlobals()
  uninstallMemoryStorage()
})

/** An account's files, with lab.scm and other.scm. */
async function account() {
  const files = new MockFileSystem()
  await files.saveFile('lab.scm', 'lab')
  await files.saveFile('other.scm', 'other')
  return files
}

/** Opens Scamper, signed in as `user`, after closing it if it is open. */
async function visit(user: string | null = 'ada', files = fs) {
  leave()
  session.user = user
  FS.setBackend(FS.localBackend(files))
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
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()
}

const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })

function type(text: string) {
  fireEvent.input(editor(), { target: { value: text } })
}

async function click(name: string, role: 'button' | 'menuitem' = 'button') {
  getByRole(document.body, role, { name }).click()
  await flushPromises()
}

/** Closes the dialogs on screen, and returns what they said. */
async function read(): Promise<string[]> {
  const said: string[] = []
  for (;;) {
    const dialog = queryByRole(document.body, 'dialog')
    if (dialog === null) return said
    said.push(dialog.textContent)
    await click('OK')
  }
}

/** Drops the dialogs that are still waiting. */
function dialogs() {
  for (let i = 0; i < 5; i++) queryByRole(document.body, 'button', { name: 'OK' })?.click()
}

/** Saves as the IDE does when its page is hidden or closes. */
async function hidePage() {
  window.dispatchEvent(new Event('pagehide'))
  await flushPromises()
}

async function reconnect() {
  vi.stubGlobal('fetch', () => Promise.resolve({ ok: true, status: 200 } as Response))
  Connectivity.start('https://files.example/api/v1')
  await Connectivity.checkNow()
  await flushPromises()
}

async function editOffline(text: string) {
  await click('Open lab.scm')
  Connectivity.reportUnreachable()
  type(text)
  await hidePage()
}

const saved = 'Scamper saved the changes to lab.scm that were still in this browser.'

test('edits made offline are saved the next time', async () => {
  await visit()
  await editOffline('lab, edited')
  expect(await fs.loadFile('lab.scm')).toBe('lab')

  await visit()
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
  expect(await read()).toEqual([expect.stringContaining(saved)])

  await visit()
  expect(await read()).toEqual([])
})

test('edits to a file that was changed elsewhere meanwhile go to a copy', async () => {
  await visit()
  await editOffline('lab, edited')
  await fs.saveFile('lab.scm', 'theirs')

  await visit()
  expect(await fs.loadFile('lab.scm')).toBe('theirs')
  expect(await fs.loadFile('lab (from this browser).scm')).toBe('lab, edited')
  expect(await read()).toEqual([expect.stringContaining('Changed in two places')])
  getByRole(document.body, 'button', { name: 'Open lab (from this browser).scm' })
})

test('edits saved after reconnecting are not mentioned', async () => {
  await visit()
  await editOffline('lab, edited')
  await reconnect()
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
  expect(await read()).toEqual([])

  await fs.saveFile('lab.scm', 'changed on another computer')
  await visit()
  expect(await fs.loadFile('lab.scm')).toBe('changed on another computer')
  expect(await read()).toEqual([])
})

test('edits from after the session ended wait for the same account', async () => {
  await visit()
  await click('Open lab.scm')
  vi.spyOn(fs, 'saveFile').mockRejectedValue(new NotSignedInError())
  type('lab, edited')
  await hidePage()
  expect(document.body.textContent).toContain('kept in this browser')

  await visit(null, new MockFileSystem())
  expect(await read()).toEqual([])
  const others = await account()
  await visit('grace', others)
  expect(await read()).toEqual([])
  expect(await others.loadFile('lab.scm')).toBe('lab')

  await visit('ada')
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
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
  await click('Open lab.scm')
  vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new NotSignedInError())
  type('lab, edited')
  await hidePage()
  expect(unload()).toBe(true)

  expect(await signIn('grace@example.edu')).toBe(false)
  await hidePage()
  expect(await fs.loadFile('lab.scm')).toBe('lab')

  await visit('ada')
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
})

test.each(['saveFile', 'loadFile'])(
  'what is typed while another file opens is kept, if %s hangs', async (method) => {
    await visit()
    await click('Open lab.scm')
    type('lab, edited')
    vi.spyOn(fs, method as 'saveFile').mockImplementationOnce(() =>
      new Promise(() => { /* no reply */ }))
    await click('Open other.scm')
    type('lab, edited more')
    await hidePage()

    await visit()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited more')
  })

test('what is typed while a save runs is kept when the page closes', async () => {
  await visit()
  await click('Open lab.scm')
  // It gets there, but the page is gone by then.
  const save = fs.saveFile.bind(fs)
  vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
    await save(...args)
    await new Promise(() => { /* no reply */ })
  })
  type('lab, edited')
  await hidePage()
  type('lab, edited more')
  await hidePage()

  await visit()
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited more')
  expect(await read()).toEqual([expect.stringContaining(saved)])
})

test('a save that worked as the page closed is not mentioned', async () => {
  await visit()
  await click('Open lab.scm')
  const save = fs.saveFile.bind(fs)
  vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
    await save(...args)
    await new Promise(() => { /* no reply */ })
  })
  type('lab, edited')
  await hidePage()

  await visit()
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
  expect(await read()).toEqual([])
})

test('edits that the student gave up on do not come back', async () => {
  await visit()
  await editOffline('lab, edited')
  await click('File', 'menuitem')
  await click('Close File', 'menuitem')
  await click('Close and lose changes')

  await visit()
  expect(await fs.loadFile('lab.scm')).toBe('lab')
  expect(await read()).toEqual([])
})

test('edits wait for the connection, and are not replaced by new ones', async () => {
  await visit()
  await editOffline('lab, edited')

  leave()
  vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new ServerUnreachableError())
  await visit()
  expect(await read()).toEqual([expect.stringContaining('Scamper is offline')])
  await reconnect()
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
  expect(await read()).toEqual([expect.stringContaining(saved)])
})

// The editor has other line breaks than a file from Windows, which looked as if
// someone else had changed it (#902).
test('edits to a file from Windows are saved to it, even while it is open', async () => {
  await fs.saveFile('lab.scm', 'one\r\ntwo\r\n')
  await visit()
  await editOffline('one, edited\ntwo\n')

  leave()
  vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('No room.'))
  await visit()
  await read()
  await click('Open lab.scm')
  Connectivity.reportUnreachable()
  await reconnect()
  expect(await fs.loadFile('lab.scm')).toBe('one, edited\ntwo\n')
  expect(await read()).toEqual([expect.stringContaining(saved)])
  expect(await fs.fileExists('lab (from this browser).scm')).toBe(false)
})

test('edits that the server refuses are named, and kept', async () => {
  await visit()
  await editOffline('lab, edited')

  leave()
  vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('No room.'))
  await visit()
  const [message, ...others] = await read()
  expect(message).toContain('Could not save the changes to lab.scm')
  expect(message).toContain('No room.')
  expect(others).toEqual([])
  // New edits to the same file are apart from those.
  await editOffline('something else')

  await visit()
  expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
  expect(await fs.loadFile('lab (from this browser).scm')).toBe('something else')
})

test('nothing is kept of files that are in this browser anyway', async () => {
  await visit(null)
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
