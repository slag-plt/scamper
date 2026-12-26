import { mount } from '@vue/test-utils'
import { getByRole, queryByRole, waitFor } from '@testing-library/dom'
import { page, userEvent } from 'vitest/browser'
import { nextTick } from 'vue'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import { loadProjectPrefs, setFoldersOpen } from '../../../src/app/web/project-prefs'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { MockFileSystem } from '../../stubs/mock-file-system'

// Dragging in the file drawer (#570), which jsdom cannot do.

await initialize()

let fs: MockFileSystem
let unmount: () => void = () => undefined

const button = (name: string) => getByRole(document.body, 'button', { name })
const names = async () => (await fs.getFileList()).map((file) => file.name).sort()

beforeEach(async () => {
  localStorage.clear()
  loadProjectPrefs({ id: 'scratch', isScratch: true })
  setFoldersOpen(['labs'], true)
  await page.viewport(1200, 800)
  fs = new MockFileSystem()
  FS.setBackend(FS.localBackend(fs))
  for (const name of ['a.scm', 'labs/b.scm', 'labs/week 1/c.scm', 'old/d.scm']) {
    await fs.saveFile(name, `; ${name}`)
  }
  const wrapper = mount(IdeApp, { attachTo: document.body })
  unmount = () => { wrapper.unmount() }
  await waitFor(() => button('Open labs/b.scm'))
})

afterEach(() => {
  unmount()
  vi.restoreAllMocks()
  document.body.innerHTML = ''
})

/** Drags with the mouse, as a student does. */
async function drag(from: string, to: string) {
  await userEvent.dragAndDrop(button(from), button(to))
}

/** What the browser would hold for files from the computer, or for text. */
function dataWith(...items: (File | string)[]): DataTransfer {
  const data = new DataTransfer()
  for (const item of items) {
    if (item instanceof File) data.items.add(item)
    else data.setData('text/plain', item)
  }
  return data
}

/** Drags without waiting for what comes of it. */
function dragNow(from: string, to: string) {
  const data = new DataTransfer()
  // The mouse does this.
  button(from).focus({ preventScroll: true })
  send('dragstart', button(from), data)
  send('dragover', button(to), data)
  send('drop', button(to), data)
  send('dragend', button(from), data)
}

/** Makes each rename take a while, as on a slow connection. */
function renameSlowly() {
  const rename = fs.renameFile.bind(fs)
  return vi.spyOn(fs, 'renameFile').mockImplementation(async (from, to) => {
    await new Promise((resolve) => setTimeout(resolve, 100))
    await rename(from, to)
  })
}

/** Closes the message on screen, which would be there in the next test too. */
async function closeMessage(): Promise<string | null> {
  const message = await waitFor(() => getByRole(document.body, 'dialog'))
  button('OK').click()
  await waitFor(() => { expect(message.isConnected).toBe(false) })
  return message.textContent
}

/** Sends an event that the browser would, and returns whether the drawer takes it. */
function send(type: string, at: Element, dataTransfer: DataTransfer, to?: Element): boolean {
  return !at.dispatchEvent(new DragEvent(type, {
    bubbles: true, cancelable: true, dataTransfer, relatedTarget: to,
  }))
}

test.each([
  ['a closed folder', 'Open a.scm', 'Folder old', 'a.scm', 'old/a.scm', 'Folder old'],
  ['a file in a folder', 'Open a.scm', 'Open labs/b.scm', 'a.scm', 'labs/a.scm', 'Open labs/a.scm'],
  ['a folder in a folder', 'Open a.scm', 'Folder labs/week 1', 'a.scm', 'labs/week 1/a.scm', 'Folder labs/week 1'],
  ['the folder around its own', 'Open labs/week 1/c.scm', 'Open labs/b.scm', 'labs/week 1/c.scm', 'labs/c.scm', 'Open labs/c.scm'],
  ['a file in no folder', 'Open labs/b.scm', 'Open a.scm', 'labs/b.scm', 'b.scm', 'Open b.scm'],
])('a file goes to %s', async (_, from, to, before, after, focused) => {
  if (from.includes('week 1')) setFoldersOpen(['labs/week 1'], true)
  await waitFor(() => button(from))
  const contents = await fs.loadFile(before)
  await drag(from, to)
  await waitFor(async () => { expect(await names()).toContain(after) })
  expect(await names()).not.toContain(before)
  expect(await fs.loadFile(after)).toBe(contents)
  await waitFor(() => {
    expect(document.activeElement?.getAttribute('aria-label')).toBe(focused)
  })
})

test('a file that is dropped on its own folder stays there', async () => {
  const rename = vi.spyOn(fs, 'renameFile')
  await drag('Open labs/b.scm', 'Folder labs')
  await drag('Open a.scm', 'Folder old')
  await waitFor(() => { expect(rename).toHaveBeenCalled() })
  expect(rename.mock.calls).toEqual([['a.scm', 'old/a.scm']])
})

test('a file does not replace another', async () => {
  await fs.saveFile('old/a.scm', 'Not this')
  await drag('Open a.scm', 'Folder old')
  expect(await closeMessage()).toContain('old/a.scm already exists')
  expect(await names()).toContain('a.scm')
  expect(await fs.loadFile('old/a.scm')).toBe('Not this')
})

test('of two files with one name that are dropped quickly, both are kept', async () => {
  await fs.saveFile('labs/a.scm', 'The other one')
  // Any change makes the drawer list the files again.
  await drag('Open labs/b.scm', 'Folder old')
  await waitFor(() => button('Open labs/a.scm'))
  renameSlowly()
  dragNow('Open a.scm', 'Folder old')
  dragNow('Open labs/a.scm', 'Folder old')
  expect(await closeMessage()).toContain('old/a.scm already exists')
  expect(await fs.loadFile('old/a.scm')).toBe('; a.scm')
  expect(await fs.loadFile('labs/a.scm')).toBe('The other one')
})

test('a file from the computer and one of the drawer with its name are both kept', async () => {
  const save = fs.saveFile.bind(fs)
  vi.spyOn(fs, 'saveFile').mockImplementation(async (...args) => {
    await new Promise((resolve) => setTimeout(resolve, 100))
    await save(...args)
  })
  send('drop', button('Folder old'), dataWith(new File(['uploaded'], 'a.scm')))
  dragNow('Open a.scm', 'Folder old')
  expect(await closeMessage()).toContain('old/a.scm already exists')
  expect(await fs.loadFile('old/a.scm')).toBe('uploaded')
  expect(await fs.loadFile('a.scm')).toBe('; a.scm')
})

test('a file that is dropped again before it has moved is moved once', async () => {
  const rename = renameSlowly()
  dragNow('Open a.scm', 'Folder old')
  dragNow('Open a.scm', 'Folder labs')
  dragNow('Open labs/b.scm', 'Folder old')
  await waitFor(async () => { expect(await names()).toContain('old/b.scm') })
  expect(rename.mock.calls).toEqual([['a.scm', 'old/a.scm'], ['labs/b.scm', 'old/b.scm']])
  expect(queryByRole(document.body, 'dialog')).toBeNull()
})

test('a file does not move while one is loading', async () => {
  const rename = vi.spyOn(fs, 'renameFile')
  let load: (text: string) => void = () => undefined
  const loadFile = vi.spyOn(fs, 'loadFile').mockImplementationOnce(() => new Promise((resolve) => { load = resolve }))
  button('Open a.scm').click()
  await waitFor(() => { expect(loadFile).toHaveBeenCalled() })
  dragNow('Open a.scm', 'Folder old')
  load('; a.scm')
  await waitFor(() => button('Actions for a.scm'))
  await new Promise((resolve) => setTimeout(resolve, 50))
  expect(rename).not.toHaveBeenCalled()
})

test('the drawer stays where it is, for the next file', async () => {
  for (let i = 10; i < 40; i++) await fs.saveFile(`labs/f${i.toString()}.scm`, '1')
  await drag('Open labs/b.scm', 'Folder old')
  await waitFor(() => button('Open labs/f39.scm'))
  setFoldersOpen(['labs/week 1'], true)
  await waitFor(() => button('Open labs/week 1/c.scm'))
  const drawer = document.querySelector<HTMLElement>('.file-drawer')
  if (drawer === null) throw new Error('There is no drawer')
  drawer.style.cssText = 'flex: none; height: 120px; overflow: auto'
  button('Open a.scm').scrollIntoView({ block: 'end' })
  const { scrollTop } = drawer
  expect(scrollTop).toBeGreaterThan(200)
  // At the top, so out of sight.
  dragNow('Open a.scm', 'Folder labs/week 1')
  await waitFor(() => {
    expect(document.activeElement?.getAttribute('aria-label')).toBe('Open labs/week 1/a.scm')
  })
  // By a line or two, for the row that came and the one that went.
  expect(Math.abs(drawer.scrollTop - scrollTop)).toBeLessThan(40)
})

test('an open menu closes when a file is dragged', async () => {
  button('Actions for labs').click()
  await waitFor(() => getByRole(document.body, 'menu'))
  send('dragstart', button('Open a.scm'), new DataTransfer())
  await waitFor(() => { expect(queryByRole(document.body, 'menu')).toBeNull() })
})

test('a drag that is cancelled leaves nothing behind', async () => {
  const data = new DataTransfer()
  send('dragstart', button('Open a.scm'), data)
  expect(send('dragover', button('Folder old'), data)).toBe(true)
  send('dragend', button('Open a.scm'), data)
  await nextTick()
  expect(document.querySelector('.drop-target')).toBeNull()
  expect(send('dragover', button('Folder old'), data)).toBe(false)
})

test('a file that is dropped on the editor does not become text in it', async () => {
  button('Open labs/b.scm').click()
  const editor = await waitFor(() => {
    const content = document.querySelector('.cm-content')
    if (content?.textContent !== '; labs/b.scm') throw new Error('It is not open yet')
    return content
  })
  // Chromium refuses it for another reason too, which Firefox does not.
  const data = new DataTransfer()
  send('dragstart', button('Open a.scm'), data)
  expect(data.types).toEqual(['application/x-scamper-file'])
  const draggedOver = vi.fn()
  editor.addEventListener('dragover', draggedOver)
  await userEvent.dragAndDrop(button('Open a.scm'), editor)
  expect(draggedOver).toHaveBeenCalled()
  await new Promise((resolve) => setTimeout(resolve, 100))
  expect(editor.textContent).toBe('; labs/b.scm')
  expect(await names()).toContain('a.scm')
})

test('files from the computer go to the folder they are dropped on', async () => {
  const files = () => dataWith(new File(['1'], 'x.scm'), new File(['2'], 'y.scm'))
  send('drop', button('Folder old'), files())
  await waitFor(async () => { expect(await names()).toContain('old/y.scm') })
  expect(await names()).toContain('old/x.scm')
  // The last one is opened, which opens its folder.
  await waitFor(() => button('Open old/y.scm'))

  send('drop', button('Open a.scm'), files())
  await waitFor(async () => { expect(await names()).toContain('y.scm') })
  expect(await names()).toContain('x.scm')
})

test('what takes a drop is marked for as long as something is over it', async () => {
  const marked = () => [...document.querySelectorAll('.drop-target, .ide-sidebar.drag-over')]
    .map((element) => element.getAttribute('data-folder') ?? 'the drawer')
  const [inLabs, outside] = [button('Open labs/b.scm'), button('Open a.scm')]
  const files = dataWith(new File(['1'], 'x.scm'))

  expect(send('dragover', inLabs, files)).toBe(true)
  await nextTick()
  expect(marked()).toEqual(['labs'])
  // To something else in the drawer, and then out of it.
  send('dragleave', inLabs, files, outside)
  await nextTick()
  expect(marked()).toEqual(['labs'])
  send('dragover', outside, files)
  await nextTick()
  expect(marked()).toEqual(['the drawer'])
  send('dragleave', outside, files, document.body)
  await nextTick()
  expect(marked()).toEqual([])
  // A folder in a folder, and then a drop.
  const inner = button('Folder labs/week 1')
  send('dragover', inner, files)
  await nextTick()
  expect(marked()).toEqual(['labs/week 1'])
  send('drop', inner, files)
  await nextTick()
  expect(marked()).toEqual([])
  await waitFor(async () => { expect(await names()).toContain('labs/week 1/x.scm') })
})

test('the drawer does not take text, nor a file dragged in another window', () => {
  const other = new DataTransfer()
  other.setData('application/x-scamper-file', 'a.scm')
  for (const data of [dataWith('some text'), other]) {
    expect(send('dragover', button('Folder old'), data)).toBe(false)
  }
  // The browser puts text in the search field.
  expect(send('drop', getByRole(document.body, 'searchbox'), dataWith('some text'))).toBe(false)
})

test('nothing can be dropped while a folder is moved', async () => {
  const rename = fs.renameFile.bind(fs)
  let goOn: () => void = () => undefined
  const renamed = vi.spyOn(fs, 'renameFile').mockImplementation(async (from, to) => {
    await new Promise<void>((resolve) => { goOn = resolve })
    await rename(from, to)
  })
  button('Actions for labs').click()
  ;(await waitFor(() => getByRole(document.body, 'menuitem', { name: 'Rename…' }))).click()
  const name = await waitFor(() => getByRole(document.body, 'textbox', { name: /new name/ }))
  await userEvent.fill(name, 'zoo')
  button('OK').click()
  const drawer = await waitFor(() => {
    const busy = document.querySelector('.file-drawer[aria-busy="true"]')
    expect(busy).not.toBeNull()
    return busy as HTMLElement
  })
  const files = dataWith(new File(['1'], 'x.scm'))
  // The browser would open a file that the drawer leaves to it.
  Object.defineProperty(files, 'dropEffect', { value: 'copy', writable: true })
  expect(send('dragover', drawer, files)).toBe(true)
  expect(files.dropEffect).toBe('none')
  await nextTick()
  expect(document.querySelector('.drop-target, .drag-over')).toBeNull()
  expect(send('drop', drawer, files)).toBe(true)
  goOn()
  await waitFor(() => { expect(renamed).toHaveBeenCalledTimes(2) })
  goOn()
  await waitFor(() => button('Folder zoo'))
  await new Promise((resolve) => setTimeout(resolve, 100))
  expect(queryByRole(document.body, 'dialog')).toBeNull()
  expect(await names()).not.toContain('x.scm')
})
