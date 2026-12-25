import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import * as FS from '../../src/fs'
import { ServerFileSystem } from '../../src/fs/server'
import { ServerHistory } from '../../src/history/server'
import { MemoryFileStore } from '../../server/src/store'
import { MemoryHistoryStore } from '../../server/src/history-store'
import { answer, BASE_URL, USER } from '../stubs/file-server'
import { initialize } from '../../src/scamper'

// Regression for issue #887: whatever makes a file asked whether its name was
// taken of a list from the last time the files were listed. One made on another
// computer since then was replaced without a question.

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

await initialize()

let stores: { files: MemoryFileStore; history: MemoryHistoryStore }
let unmount: () => void

const write = (filename: string, text: string) =>
  stores.files.write(USER, filename, new TextEncoder().encode(text))

async function onServer(filename: string): Promise<string> {
  return new TextDecoder().decode((await stores.files.read(USER, filename)) ?? undefined)
}

// The IDE has lab.scm open, and then new.scm is made on another computer.
beforeEach(async () => {
  stores = { files: new MemoryFileStore(), history: new MemoryHistoryStore() }
  vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
    answer(stores, input, init))
  await write('lab.scm', 'lab')
  FS.setBackend({
    fs: ServerFileSystem.create(BASE_URL),
    history: ServerHistory.create(BASE_URL),
  })
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()
  getByRole(document.body, 'button', { name: 'Open lab.scm' }).click()
  await flushPromises()
  await write('new.scm', 'from home')
})

afterEach(() => {
  unmount()
  Connectivity.stop()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
})

async function click(role: 'button' | 'menuitem', name: string | RegExp) {
  getByRole(document.body, role, { name }).click()
  await flushPromises()
}

/** Answers the prompt on screen with `name`. */
async function enterName(name = 'new.scm') {
  const prompt = getByRole(document.body, 'dialog', { name: /file|save as/i })
  fireEvent.input(getByRole(prompt, 'textbox'), { target: { value: name } })
  getByRole(prompt, 'button', { name: 'OK' }).click()
  await flushPromises()
}

const actions: Record<string, () => Promise<void>> = {
  create: async () => {
    await click('button', 'Create file')
    await enterName()
  },
  'save as': async () => {
    await click('menuitem', 'File')
    await click('menuitem', /^Save As/)
    await enterName()
  },
  duplicate: async () => {
    await click('button', 'Actions for lab.scm')
    await click('menuitem', /^Duplicate/)
    await enterName()
  },
  rename: async () => {
    await click('button', 'Actions for lab.scm')
    await click('menuitem', /^Rename/)
    await enterName()
  },
  upload: async () => {
    const drawer = getByRole(document.body, 'button', { name: 'Open lab.scm' })
    fireEvent.drop(drawer, {
      dataTransfer: { types: ['Files'], files: [new File(['uploaded'], 'new.scm')] },
    })
    await flushPromises()
  },
}

test.each(Object.keys(actions))(
  '%s says that the name is taken', async (action) => {
    await actions[action]()
    expect(document.body.textContent).toContain('already exists')
    expect(await onServer('new.scm')).toBe('from home')
    // And the student can see the file it is about.
    expect(queryByRole(document.body, 'button', { name: 'Open new.scm' })).not.toBeNull()
  })

const naming: [string, RegExp][] = [['rename', /^Rename/], ['duplicate', /^Duplicate/]]

// MariaDB takes `new.scm ` for `new.scm`, though the in-memory store does not.
test.each(naming)('%s ignores spaces around the name', async (_, item) => {
  await click('button', 'Actions for lab.scm')
  await click('menuitem', item)
  await enterName(' new.scm ')
  expect(document.body.textContent).toContain('already exists')
})

// The question about the history of a deleted file can stay open for long.
test.each(naming)('%s notices a file made while it asks something', async (_, item) => {
  const history = ServerHistory.create(BASE_URL)
  await history.record('old.scm', 'old', new Date(), { force: true })
  await history.markDeleted('old.scm')
  await click('button', 'Actions for lab.scm')
  await click('menuitem', item)
  await enterName('old.scm')
  await write('old.scm', 'from home')
  await click('button', 'Discard them')
  expect(document.body.textContent).toContain('already exists')
  expect(await onServer('old.scm')).toBe('from home')
})

// The server and the browser refuse some names, such as very long ones.
test('a new file that cannot be made says why in a message one can close', async () => {
  vi.spyOn(ServerFileSystem.prototype, 'saveFile')
    .mockRejectedValueOnce(new Error('Name is not allowed'))
  await click('button', 'Create file')
  await enterName('long.scm')
  const message = getByRole(document.body, 'dialog', { name: 'Could not create long.scm' })
  expect(message.textContent).toContain('Name is not allowed')
  getByRole(message, 'button', { name: 'OK' }).click()
  await flushPromises()
  expect(queryByRole(document.body, 'dialog')).toBeNull()
})

// The connection can drop between two heartbeats, so the first to notice is the
// request that asks for the names.
test.each(Object.keys(actions))(
  '%s without a connection says so, and changes nothing', async (action) => {
    // Up to the name being entered, and no further.
    let connected = true
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      connected
        ? answer(stores, input, init)
        : Promise.reject(new TypeError('Failed to fetch')))
    const getFileList = vi.spyOn(ServerFileSystem.prototype, 'getFileList')
      .mockImplementationOnce(function (this: ServerFileSystem) {
        connected = false
        return ServerFileSystem.prototype.getFileList.call(this)
      })
    try {
      await actions[action]()
      await flushPromises()
      expect(getByRole(document.body, 'dialog', { name: 'Scamper is offline' }))
        .toBeTruthy()
      expect(queryByRole(document.body, 'textbox', { name: 'Source code' }))
        .toHaveValue('lab')
      expect(await onServer('new.scm')).toBe('from home')
    } finally {
      getFileList.mockRestore()
    }
  })

// Restoring keeps what the file holds in its history first, if there is a file.
test('recovering a deleted file keeps one that was made again elsewhere', async () => {
  await click('button', 'Actions for lab.scm')
  await click('menuitem', 'Delete')
  await click('button', 'Delete')
  await write('lab.scm', 'made again')

  await click('button', 'File history')
  await click('button', 'Recover this version')

  expect(await onServer('lab.scm')).toBe('lab')
  const history = ServerHistory.create(BASE_URL)
  const { snapshots } = await history.index('lab.scm')
  const versions = await Promise.all(
    snapshots.map(({ id }) => history.read('lab.scm', id)))
  expect(versions).toContain('made again')
})
