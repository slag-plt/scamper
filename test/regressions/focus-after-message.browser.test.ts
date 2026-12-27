import { mount } from '@vue/test-utils'
import { getByRole, waitFor } from '@testing-library/dom'
import { page, userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import ModalHost from '../../src/app/web/components/ModalHost.vue'
import { openFolders, setFoldersOpen } from '../../src/app/web/project-prefs'
import { modalAlert, modalConfirm } from '../../src/app/web/composables/use-modals'
import * as FS from '../../src/fs'
import { ServerUnreachableError } from '../../src/fs/unreachable'
import { initialize } from '../../src/scamper'
import '../../src/app/web/renderers'
import { MockFileSystem } from '../stubs/mock-file-system'

// #898: after a message was answered with one of its buttons, the focus was on the
// page as a whole, so someone who uses the keyboard had to start over at its top.
// jsdom has no showModal, so this needs a browser.

await initialize()

let fs: MockFileSystem
let unmount: () => void = () => undefined

afterEach(() => {
  unmount()
  vi.restoreAllMocks()
  document.body.innerHTML = ''
})

const button = (name: string) => getByRole(document.body, 'button', { name })
const dialog = () => getByRole(document.body, 'dialog')
const focused = () => document.activeElement?.getAttribute('aria-label')

/** Answers the message on screen with the keyboard, after typing `text` if it is given. */
async function answer(label: string, text?: string) {
  const answered = await waitFor(dialog)
  if (text !== undefined) await userEvent.fill(getByRole(answered, 'textbox'), text)
  getByRole(answered, 'button', { name: label }).focus()
  await userEvent.keyboard('{Enter}')
  await waitFor(() => { expect(answered.isConnected).toBe(false) })
}

async function press(name: string) {
  button(name).focus()
  await userEvent.keyboard('{Enter}')
}

async function pick(name: string, action: string) {
  await press(`Actions for ${name}`)
  // Not with the arrow keys, since how many of them it takes is not the point.
  ;(await waitFor(() => getByRole(document.body, 'menuitem', { name: action }))).click()
}

test('the next of two messages stays, and then the focus goes back', async () => {
  const opener = document.createElement('button')
  opener.setAttribute('aria-label', 'opener')
  document.body.append(opener)
  opener.focus()
  const wrapper = mount(ModalHost, { attachTo: document.body })
  unmount = () => { wrapper.unmount() }
  const first = modalAlert({ message: 'First' })
  const second = modalConfirm({ message: 'Second' })
  await answer('OK')
  await first
  // The first dialog says a moment later that it was closed.
  await new Promise((resolve) => setTimeout(resolve, 50))
  expect(dialog().textContent).toContain('Second')
  await answer('OK')
  expect(await second).toBe(true)
  expect(focused()).toBe('opener')
})

// Of the administrators' page, where that would sign someone out (#920).
test.each([[true, false], [undefined, true]])(
  'pressing Enter twice confirms a question, unless it starts at Cancel (%s)',
  async (startsAtCancel, isConfirmed) => {
    const opener = document.createElement('button')
    let answered: Promise<boolean> | undefined
    opener.addEventListener('click', () => {
      answered ??= modalConfirm({ message: 'Sign out Ada?', startsAtCancel })
    })
    document.body.append(opener)
    opener.focus()
    const wrapper = mount(ModalHost, { attachTo: document.body })
    unmount = () => { wrapper.unmount() }
    await userEvent.keyboard('{Enter}')
    await waitFor(dialog)
    await userEvent.keyboard('{Enter}')
    expect(await answered).toBe(isConfirmed)
  },
)

/** Fails after the drawer has lost the focus, since it cannot be used meanwhile. */
async function failingSlowly(error: Error): Promise<void> {
  await waitFor(() => { expect(document.activeElement).toBe(document.body) })
  throw error
}

/** What someone does with the keyboard, and what then has the focus. */
const cases: [what: string, act: () => Promise<void>, then: string][] = [
  ['cancelling a new file', async () => {
    await press('Create file')
    await answer('Cancel')
  }, 'Create file'],
  ['making a folder', async () => {
    await press('Create folder')
    await answer('OK', 'new')
  }, 'Create folder'],
  ['two messages, one after the other', async () => {
    await press('Create folder')
    await answer('OK', 'labs')
    await answer('OK')
  }, 'Create folder'],
  ['making a file in a folder', async () => {
    await pick('labs', 'New File…')
    await answer('OK', 'c.scm')
  }, 'Actions for labs'],
  ['renaming a file', async () => {
    await pick('a.scm', 'Rename…')
    await answer('OK', 'z.scm')
  }, 'Open z.scm'],
  ['moving a file', async () => {
    await pick('a.scm', 'Move to…')
    await answer('Move')
  }, 'Open labs/a.scm'],
  ['renaming a folder', async () => {
    await pick('labs', 'Rename…')
    await answer('OK', 'zoo')
  }, 'Folder zoo'],
  ['moving a folder into one that is closed', async () => {
    await pick('old', 'Move to…')
    await answer('Move')
  }, 'Folder labs'],
  ['moving a folder that then stays', async () => {
    vi.spyOn(fs, 'renameFile').mockImplementation(() => failingSlowly(new Error('No room')))
    await pick('labs', 'Rename…')
    await answer('OK', 'zoo')
    await answer('OK')
  }, 'Folder labs'],
  ['renaming a folder without a connection', async () => {
    vi.spyOn(fs, 'renameFile').mockImplementation(() => {
      vi.spyOn(fs, 'getFileList').mockRejectedValue(new ServerUnreachableError())
      return failingSlowly(new ServerUnreachableError())
    })
    await pick('labs', 'Rename…')
    await answer('OK', 'zoo')
    await answer('OK')
  }, 'Folder labs'],
  ['renaming a folder that is gone', async () => {
    await fs.deleteFile('labs/c1.scm')
    await fs.deleteFile('labs/d.scm')
    await pick('labs', 'Rename…')
    await answer('OK', 'zoo')
    await answer('OK')
  }, 'Folder old'],
  ['deleting a file', async () => {
    await pick('a.scm', 'Delete')
    await answer('Delete')
  }, 'Open b.scm'],
  ['deleting the last file of the list', async () => {
    button('Open b.scm').click()
    await waitFor(() => button('Actions for b.scm'))
    await pick('b.scm', 'Delete')
    await answer('Delete')
  }, 'Open a.scm'],
  ['deleting a file that is gone', async () => {
    vi.spyOn(fs, 'deleteFile').mockImplementation(async (name) => {
      await MockFileSystem.prototype.deleteFile.call(fs, name)
      throw new Error('There is no such file')
    })
    await pick('a.scm', 'Delete')
    await answer('Delete')
    await answer('OK')
  }, 'Open b.scm'],
  ['deleting a folder in another', async () => {
    await fs.saveFile('old/more/f.scm', '1')
    await press('Folder old')
    await pick('old', 'New Folder…')
    await answer('OK', 'inner')
    await waitFor(() => button('Folder old/inner'))
    await pick('old/inner', 'Delete')
    await answer('Delete')
  }, 'Folder old/more'],
  ['deleting a folder that then stays', async () => {
    vi.spyOn(fs, 'deleteFile').mockImplementation(() => failingSlowly(new Error('It is stuck')))
    await pick('labs', 'Delete')
    await answer('Delete')
    await answer('OK')
  }, 'Folder labs'],
]

async function mountIde(...names: string[]) {
  for (const name of names) await fs.saveFile(name, '1')
  const wrapper = mount(IdeApp, { attachTo: document.body })
  unmount = () => { wrapper.unmount() }
  await waitFor(() => button(`Open ${names[0]}`))
  button(`Open ${names[0]}`).click()
  await waitFor(() => button(`Actions for ${names[0]}`))
}

beforeEach(async () => {
  localStorage.clear()
  setFoldersOpen([...openFolders.value], false)
  await page.viewport(1200, 800)
  fs = new MockFileSystem()
  FS.setBackend(FS.localBackend(fs))
})

test.each(cases)('after %s', async (_, act, then) => {
  await mountIde('a.scm', 'b.scm', 'labs/c1.scm', 'labs/d.scm', 'old/e.scm')
  await act()
  await waitFor(() => { expect(focused()).toBe(then) })
})

test('after deleting the last file', async () => {
  await mountIde('a.scm')
  await pick('a.scm', 'Delete')
  await answer('Delete')
  await waitFor(() => { expect(focused()).toBe('Create file') })
})

test('someone who has gone elsewhere meanwhile stays there', async () => {
  await mountIde('a.scm', 'labs/b.scm')
  const rename = fs.renameFile.bind(fs)
  vi.spyOn(fs, 'renameFile').mockImplementation(async (from, to) => {
    getByRole(document.body, 'searchbox').focus()
    await rename(from, to)
  })
  await pick('a.scm', 'Move to…')
  await answer('Move')
  await waitFor(() => button('Open labs/a.scm'))
  await new Promise((resolve) => setTimeout(resolve, 50))
  expect(document.activeElement).toBe(getByRole(document.body, 'searchbox'))
})
