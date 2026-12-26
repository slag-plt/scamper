import { flushPromises, mount } from '@vue/test-utils'
import {
  fireEvent, findByRole, getByRole, queryAllByRole, queryByRole, within,
} from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { setShowHiddenFiles } from '../../../src/app/web/file-prefs'
import { openFolders, setFoldersOpen } from '../../../src/app/web/project-prefs'
import { FlatFileHistory } from '../../../src/history/flat-file'
import { initialize } from '../../../src/scamper'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

vi.mock('../../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)

vi.mock(
  '../../../src/app/web/components/ResultsPane.vue',
  () => import('../../stubs/MockResultsPane.vue'),
)

await initialize()

// The folders of the file drawer (#570), as a student works with them.

let fs: MockFileSystem
let unmount: () => void

/** Mounts the IDE over `names`, each file with its own name in it. */
async function mountWith(...names: string[]) {
  for (const name of names) await fs.saveFile(name, `; ${name}`)
  const wrapper = mount(IdeApp, { attachTo: document.body })
  unmount = () => { wrapper.unmount() }
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()
}

beforeEach(() => {
  installMemoryStorage()
  setFoldersOpen([...openFolders.value], false)
  fs = new MockFileSystem()
  FS.setBackend(FS.localBackend(fs))
})

afterEach(() => {
  unmount()
  vi.restoreAllMocks()
  setShowHiddenFiles(false)
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

const button = (name: string | RegExp) => getByRole(document.body, 'button', { name })
const shown = () => document.body.textContent

async function click(name: string | RegExp) {
  button(name).click()
  await flushPromises()
}

async function pick(item: string, action: string) {
  await click(`Actions for ${item}`)
  getByRole(document.body, 'menuitem', { name: action }).click()
  await flushPromises()
}

/** Answers the dialog on screen, after typing `text` if it is given. */
async function answer(label: string, text?: string) {
  const dialog = getByRole(document.body, 'dialog')
  if (text !== undefined) {
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: text } })
  }
  getByRole(dialog, 'button', { name: label }).click()
  await flushPromises()
}

/** Chooses `folder` in Move to…. @returns the folders that there were to choose from */
async function moveTo(folder: string): Promise<string[]> {
  const list = getByRole<HTMLSelectElement>(document.body, 'combobox')
  const labels = within(list).getAllByRole('option').map((o) => o.textContent.trim())
  fireEvent.change(list, { target: { value: folder } })
  await answer('Move')
  return labels
}

/** @returns the rows of the drawer, by what a screen reader calls them */
const rows = () => {
  const drawer = getByRole(document.body, 'complementary', { name: 'Files' })
  return queryAllByRole(drawer, 'button', { name: /^(Open|Folder) / })
    .map((b) => b.getAttribute('aria-label'))
}

const stored = async () =>
  (await fs.getFileList()).map((f) => f.name).filter((n) => !n.endsWith('.history')).sort()

const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })
const editorText = () => editor().value
const edit = (text: string) => { fireEvent.input(editor(), { target: { value: text } }) }

describe('what the drawer shows', () => {
  test('is the files alone, for someone without folders', async () => {
    await mountWith('a.scm', 'b.scm')
    expect(rows()).toEqual(['Open a.scm', 'Open b.scm'])
  })

  test('a folder opens and closes, and says which it is', async () => {
    await mountWith('a.scm', 'labs/lab1.scm', 'labs/week 1/data.csv')
    expect(rows()).toEqual(['Folder labs', 'Open a.scm'])
    expect(button('Folder labs').getAttribute('aria-expanded')).toBe('false')

    await click('Folder labs')
    expect(button('Folder labs').getAttribute('aria-expanded')).toBe('true')
    expect(rows()).toEqual(['Folder labs', 'Folder labs/week 1', 'Open labs/lab1.scm', 'Open a.scm'])
    // The folder is what it is in, so it need not say that again.
    expect(button('Open labs/lab1.scm').textContent.trim()).toBe('lab1.scm')

    await click('Folder labs')
    expect(rows()).toEqual(['Folder labs', 'Open a.scm'])
  })

  test('the folders of a file open along with it, and are still open the next time', async () => {
    await mountWith('a.scm', 'labs/week 1/lab1.scm', 'old/b.scm')
    fireEvent.input(getByRole(document.body, 'searchbox'), { target: { value: 'lab1' } })
    await flushPromises()
    await click(/^Open labs\/week 1\/lab1.scm/)
    await click('Clear search')
    expect(rows()).toEqual([
      'Folder labs', 'Folder labs/week 1', 'Open labs/week 1/lab1.scm', 'Folder old', 'Open a.scm',
    ])
    unmount()
    await mountWith()
    expect(rows()).toContain('Open labs/week 1/lab1.scm')
    expect(rows()).not.toContain('Open old/b.scm')
  })

  test('a search looks in all folders, and shows them', async () => {
    await mountWith('a.scm', 'labs/lab1.scm', 'old/lab1.scm')
    fireEvent.input(getByRole(document.body, 'searchbox'), { target: { value: 'lab1' } })
    await flushPromises()
    expect(rows().map((r) => r?.split(' at ')[0])).toEqual(['Open labs/lab1.scm', 'Open old/lab1.scm'])
    expect(button(/^Open labs\/lab1.scm/).textContent).toContain('labs/lab1.scm')
    await click(/^Open old\/lab1.scm/)
    expect(editorText()).toBe('; old/lab1.scm')
  })

  test('hidden files are in their folders', async () => {
    await mountWith('labs/lab1.scm', 'labs/.folder', 'old/.gone.scm.history')
    expect(rows()).toEqual(['Folder labs'])
    setShowHiddenFiles(true)
    setFoldersOpen(['labs', 'old'], true)
    await flushPromises()
    expect(rows()).toEqual([
      'Folder labs', 'Open labs/lab1.scm', 'Open labs/.folder',
      'Folder old', 'Open old/.gone.scm.history',
    ])
    await pick('old', 'Delete')
    expect(shown()).toContain('There are no files in old.')
  })
})

describe('in a folder', () => {
  test('New Folder makes an empty one, which stays', async () => {
    await mountWith('a.scm')
    await click('Create folder')
    await answer('OK', 'labs')
    expect(rows()).toEqual(['Folder labs', 'Open a.scm'])
    expect(shown()).toContain('Empty')
    await pick('labs', 'New Folder…')
    await answer('OK', 'week 1')
    expect(rows()).toEqual(['Folder labs', 'Folder labs/week 1', 'Open a.scm'])
    expect(await stored()).toEqual(['a.scm', 'labs/.folder', 'labs/week 1/.folder'])
  })

  test.each([
    ['a/b', 'A folder name cannot have a slash (/) in it.'],
    ['a.scm', 'File a.scm already exists!'],
    ['labs', 'Folder labs already exists!'],
  ])('a folder cannot be called %s', async (name, message) => {
    await mountWith('a.scm', 'labs/lab1.scm')
    await click('Create folder')
    await answer('OK', name)
    expect(shown()).toContain(message)
    expect(await stored()).toEqual(['a.scm', 'labs/lab1.scm'])
  })

  test('New File makes one there, and opens it', async () => {
    await mountWith('labs/.folder')
    await pick('labs', 'New File…')
    expect(shown()).toContain('for your new program in labs.')
    await answer('OK', 'lab1')
    expect(await stored()).toEqual(['labs/.folder', 'labs/lab1.scm'])
    expect(rows()).toEqual(['Folder labs', 'Open labs/lab1.scm'])
    expect(editorText()).toBe('; lab1.scm')
  })

  test('Upload File puts it there', async () => {
    await mountWith('labs/.folder')
    const input = document.createElement('input')
    vi.spyOn(input, 'click').mockImplementation(() => undefined)
    const create = document.createElement.bind(document)
    const made = vi.spyOn(document, 'createElement')
      .mockImplementation((tag: string) => tag === 'input' ? input : create(tag))
    await pick('labs', 'Upload File…')
    made.mockRestore()
    Object.defineProperty(input, 'files', { value: [new File(['1,2'], 'data.csv')] })
    input.dispatchEvent(new Event('change'))
    await vi.waitFor(async () => {
      expect(await stored()).toEqual(['labs/.folder', 'labs/data.csv'])
    })
  })
})

describe('Move to…', () => {
  test('moves the open file, with its edits and its history', async () => {
    await mountWith('a.scm', 'labs/.folder', 'labs/week 1/b.scm')
    await click('Open a.scm')
    await fs.saveFile('.a.scm.history', await historyOf('a.scm', 'an old version'))
    edit('; edited')
    await pick('a.scm', 'Move to…')
    expect(await moveTo('labs')).toEqual(['labs', 'labs/week 1'])

    expect(await stored()).toEqual(['labs/.folder', 'labs/a.scm', 'labs/week 1/b.scm'])
    expect(await fs.loadFile('labs/a.scm')).toBe('; edited')
    expect(editorText()).toBe('; edited')
    expect(rows()).toContain('Open labs/a.scm')
    const { snapshots } = await new FlatFileHistory(fs).index('labs/a.scm')
    expect(snapshots.length).toBeGreaterThan(0)
    expect(await fs.fileExists('.a.scm.history')).toBe(false)
  })

  test('is in the File menu too, and can take a file out of its folder', async () => {
    await mountWith('labs/a.scm')
    setFoldersOpen(['labs'], true)
    await flushPromises()
    await click('Open labs/a.scm')
    getByRole(document.body, 'menuitem', { name: 'File' }).click()
    await flushPromises()
    getByRole(document.body, 'menuitem', { name: 'Move to…' }).click()
    await flushPromises()
    expect(await moveTo('')).toEqual(['(No folder)'])
    expect(await stored()).toEqual(['a.scm'])
    // Nobody made the folder, so it is gone with its last file.
    expect(rows()).toEqual(['Open a.scm'])
  })

  test('is off when there is no folder', async () => {
    await mountWith('a.scm')
    await click('Open a.scm')
    await click('Actions for a.scm')
    expect(getByRole(document.body, 'menuitem', { name: 'Move to…' }).getAttribute('aria-disabled'))
      .toBe('true')
  })

  test('does not replace a file, and does nothing when cancelled', async () => {
    await mountWith('a.scm', 'labs/a.scm')
    await click('Open a.scm')
    await pick('a.scm', 'Move to…')
    await answer('Cancel')
    await pick('a.scm', 'Move to…')
    await moveTo('labs')
    expect(shown()).toContain('File labs/a.scm already exists!')
    expect(await stored()).toEqual(['a.scm', 'labs/a.scm'])
    expect(await fs.loadFile('labs/a.scm')).toBe('; labs/a.scm')
  })
})

/** @returns a history file with one version of `name` in it */
async function historyOf(name: string, contents: string, isDeleted = false): Promise<string> {
  const other = new MockFileSystem()
  const history = new FlatFileHistory(other)
  await history.record(name, contents, new Date(), { force: true })
  if (isDeleted) await history.markDeleted(name, new Date())
  return other.loadFile(`.${name}.history`)
}

describe('a folder', () => {
  const FILES = ['labs/.folder', 'labs/lab1.scm', 'labs/lab2.scm', 'labs/week 1/cat.png', 'z.scm']

  async function mountLabs(...more: string[]) {
    await mountWith(...FILES.filter((f) => !f.endsWith('.png')), ...more)
    await fs.saveBytes('labs/week 1/cat.png', new Uint8Array([1, 2]))
  }

  test('is renamed with all that is in it, and stays open', async () => {
    await mountLabs()
    await click('Folder labs')
    await click('Open labs/lab2.scm')
    const rename = vi.spyOn(fs, 'renameFile')
    await pick('labs', 'Rename…')
    expect(getByRole<HTMLInputElement>(document.body, 'textbox', { name: /new name/ }).value).toBe('labs')
    await answer('OK', 'old labs')

    expect(await stored()).toEqual(
      ['old labs/.folder', 'old labs/lab1.scm', 'old labs/lab2.scm', 'old labs/week 1/cat.png', 'z.scm'])
    expect([...await fs.loadBytes('old labs/week 1/cat.png')]).toEqual([1, 2])
    expect(editorText()).toBe('; labs/lab2.scm')
    expect(new Set(rows())).toEqual(new Set([
      'Folder old labs', 'Folder old labs/week 1', 'Open old labs/lab1.scm',
      'Open old labs/lab2.scm', 'Open z.scm',
    ]))
    expect([...openFolders.value]).toEqual(['old labs'])
    // What keeps the folder goes last.
    const order = rename.mock.calls.map(([from]) => from).filter((n) => !n.endsWith('.history'))
    expect(order.at(-1)).toBe('labs/.folder')
  })

  test('moves into another one', async () => {
    await mountLabs('old/a.scm')
    await pick('labs', 'Move to…')
    expect(await moveTo('old')).toEqual(['old'])
    expect(await stored()).toEqual([
      'old/a.scm', 'old/labs/.folder', 'old/labs/lab1.scm', 'old/labs/lab2.scm',
      'old/labs/week 1/cat.png', 'z.scm',
    ])
  })

  test('goes together with one of the same name, if the student wants that', async () => {
    await mountLabs('old/a.scm', 'old/.folder')
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    expect(shown()).toContain('There is a folder old already.')
    await answer('Cancel')
    expect(await stored()).toContain('labs/lab1.scm')
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    await answer('Move')
    expect(await stored()).toEqual([
      'old/.folder', 'old/a.scm', 'old/lab1.scm', 'old/lab2.scm', 'old/week 1/cat.png', 'z.scm',
    ])
  })

  test('does not replace files, nor go where a file is', async () => {
    await mountLabs('old/lab2.scm')
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    await answer('Move')
    expect(shown()).toContain('There are files with these names already:')
    expect(getByRole(document.body, 'dialog').textContent).toContain('old/lab2.scm')
    expect(getByRole(document.body, 'dialog').textContent).not.toContain('lab1.scm')
    await answer('OK')
    await pick('labs', 'Rename…')
    await answer('OK', 'z.scm')
    expect(shown()).toContain('z.scm is a file, not a folder')
    expect(await stored()).toEqual([...FILES, 'old/lab2.scm'].sort())
  })

  test('does not replace a file made while a question was open', async () => {
    await mountLabs('old/a.scm')
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    await fs.saveFile('old/lab1.scm', 'from another computer')
    await answer('Move')
    expect(shown()).toContain('There are files with these names already:')
    expect(await fs.loadFile('old/lab1.scm')).toBe('from another computer')
  })

  // The inner notes.scm would take the place of the outer one.
  test('does not replace its own files, when it goes out of one of the same name', async () => {
    const files = ['labs/labs/labs/notes.scm', 'labs/labs/notes.scm', 'labs/labs/z.scm']
    await mountWith(...files)
    await click('Folder labs')
    await pick('labs/labs', 'Move to…')
    await moveTo('')
    await answer('Move')
    expect(getByRole(document.body, 'dialog').textContent)
      .toContain('There are files with these names already:\n\nlabs/labs/notes.scm')
    expect(await stored()).toEqual(files)
    for (const name of files) expect(await fs.loadFile(name)).toBe(`; ${name}`)
  })

  test('goes out of one of the same name otherwise', async () => {
    await mountWith('labs/labs/a.scm', 'labs/labs/labs/b.scm', 'labs/c.scm')
    await click('Folder labs')
    await pick('labs/labs', 'Move to…')
    await moveTo('')
    await answer('Move')
    expect(await stored()).toEqual(['labs/a.scm', 'labs/c.scm', 'labs/labs/b.scm'])
  })

  test('takes along the copy of an open file that was changed in two places', async () => {
    await mountLabs()
    await click('Folder labs')
    await click('Open labs/lab1.scm')
    edit('; mine')
    await fs.saveFile('labs/lab1.scm', '; from another computer')
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    expect(shown()).toContain('Changed in two places')
    expect(await stored()).toEqual([
      'old/.folder', 'old/lab1 (from this browser).scm', 'old/lab1.scm', 'old/lab2.scm',
      'old/week 1/cat.png', 'z.scm',
    ])
    expect(await fs.loadFile('old/lab1.scm')).toBe('; from another computer')
    expect(await fs.loadFile('old/lab1 (from this browser).scm')).toBe('; mine')
    expect(editorText()).toBe('; mine')
    expect(rows()).toContain('Open old/lab1 (from this browser).scm')
  })

  test.each(['Rename…', 'Delete'])('cannot be used until %s is done', async (action) => {
    await mountLabs()
    const drawer = () => document.querySelector('.file-drawer')?.getAttribute('aria-busy')
    let finish: () => void = () => undefined
    const slow = new Promise<void>((resolve) => { finish = resolve })
    const method = action === 'Delete' ? 'deleteFile' : 'renameFile'
    const original = fs[method].bind(fs) as (...args: string[]) => Promise<void>
    vi.spyOn(fs, method).mockImplementation(async (...args: string[]) => {
      await slow
      return original(...args)
    })
    await pick('labs', action)
    if (action === 'Delete') await answer('Delete')
    else await answer('OK', 'old')
    expect(drawer()).toBe('true')
    finish()
    await vi.waitFor(() => { expect(rows()).not.toContain('Folder labs') })
    expect(drawer()).toBe('false')
  })

  test('asks once before it takes the names of deleted files', async () => {
    await mountLabs()
    for (const name of ['lab1.scm', 'lab2.scm']) {
      await fs.saveFile(`old/.${name}.history`, await historyOf(name, 'deleted', true))
    }
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    expect(getByRole(document.body, 'dialog').textContent).toContain('old/lab1.scm\nold/lab2.scm')
    await answer('Cancel')
    expect(await stored()).toEqual(FILES)
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    await answer('Discard them')
    expect(await stored()).toContain('old/lab1.scm')
    expect(queryByRole(document.body, 'dialog')).toBeNull()
  })

  test('says so if it was moved only in part, and doing it again finishes it', async () => {
    await mountLabs()
    await click('Folder labs')
    await click('Open labs/lab1.scm')
    const rename = fs.renameFile.bind(fs)
    const failing = vi.spyOn(fs, 'renameFile').mockImplementation((from, to) =>
      from === 'labs/lab2.scm' ? Promise.reject(new Error('No room')) : rename(from, to))
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    expect(shown()).toContain('No room')
    await answer('OK')
    expect(shown()).toContain('Some of the files are in old now, and the others are still in labs.')
    await answer('OK')
    expect(editorText()).toBe('; labs/lab1.scm')
    expect(rows()).toEqual(expect.arrayContaining(['Open labs/lab2.scm', 'Open old/lab1.scm']))

    failing.mockRestore()
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    await answer('Move')
    expect(await stored()).toEqual(
      ['old/.folder', 'old/lab1.scm', 'old/lab2.scm', 'old/week 1/cat.png', 'z.scm'])
  })

  test('does not move at all if the open file cannot be saved', async () => {
    await mountLabs()
    await click('Folder labs')
    await click('Open labs/lab2.scm')
    edit('; edited')
    const saving = vi.spyOn(fs, 'saveFile').mockRejectedValue(new Error('No room'))
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    expect(shown()).toContain('No room')
    saving.mockRestore()
    expect(await stored()).toEqual(FILES)
    expect(editorText()).toBe('; edited')
  })

  test('is deleted with its files after a question, and can be recovered', async () => {
    await mountLabs()
    await click('Folder labs')
    await click('Open labs/lab1.scm')
    await pick('labs', 'Delete')
    expect(shown()).toContain('delete the folder labs and the 3 files in it?')
    await answer('Cancel')
    expect(await stored()).toEqual(FILES)
    await pick('labs', 'Delete')
    await answer('Delete')
    expect(await stored()).toEqual(['z.scm'])
    expect(rows()).toEqual(['Open z.scm'])
    expect(editorText()).not.toContain('lab1')
    const deleted = (await new FlatFileHistory(fs).list()).filter((f) => f.deletedAt !== undefined)
    expect(deleted.map((f) => f.filename)).toEqual(['labs/lab1.scm'])
  })

  test('says so if it was deleted only in part', async () => {
    await mountLabs()
    const remove = fs.deleteFile.bind(fs)
    vi.spyOn(fs, 'deleteFile').mockImplementation((name) =>
      name === 'labs/lab2.scm' ? Promise.reject(new Error('It is stuck')) : remove(name))
    await pick('labs', 'Delete')
    await answer('Delete')
    expect(shown()).toContain('It is stuck')
    await answer('OK')
    expect(shown()).toContain('Some of the files in it are deleted.')
    expect(rows()).toContain('Folder labs')
  })

  describe('and then autosave still works', () => {
    // Saving waits while a file is renamed or deleted, also one that is not open.
    const actions: [string, () => Promise<void>][] = [
      ['after a folder is renamed', async () => {
        await pick('labs', 'Rename…')
        await answer('OK', 'old')
      }],
      ['after a folder is deleted', async () => {
        await pick('labs', 'Delete')
        await answer('Delete')
      }],
      ['after a folder could not be deleted', async () => {
        vi.spyOn(fs, 'deleteFile').mockRejectedValueOnce(new Error('It is stuck'))
        await pick('labs', 'Delete')
        await answer('Delete')
        await answer('OK')
      }],
    ]

    test.each(actions)('%s', async (_, act) => {
      await mountLabs()
      vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
      try {
        await click('Open z.scm')
        await act()
        edit('; edited')
        await vi.advanceTimersByTimeAsync(10_000)
        await flushPromises()
        expect(await fs.loadFile('z.scm')).toBe('; edited')
      } finally {
        vi.useRealTimers()
      }
    })
  })

  test('that moves does not take the place of a file opened meanwhile', async () => {
    await mountLabs()
    await click('Folder labs')
    await click('Open labs/lab1.scm')
    let finish: () => void = () => undefined
    const slow = new Promise<void>((resolve) => { finish = resolve })
    const load = fs.loadFile.bind(fs)
    const rename = fs.renameFile.bind(fs)
    vi.spyOn(fs, 'renameFile').mockImplementation(async (from, to) => {
      // From the File menu, which can be used while the folder moves.
      if (from === 'labs/lab1.scm') button('Open z.scm').click()
      await rename(from, to)
    })
    vi.spyOn(fs, 'loadFile').mockImplementation(async (name) => {
      if (name === 'z.scm') await slow
      // Were it opened again, then that would be after z.scm.
      if (name === 'old/lab1.scm') await slow.then(() => new Promise((r) => setTimeout(r, 20)))
      return load(name)
    })
    await pick('labs', 'Rename…')
    await answer('OK', 'old')
    finish()
    await new Promise((r) => setTimeout(r, 50))
    expect(editorText()).toBe('; z.scm')
    expect(button('Open z.scm').parentElement?.classList).toContain('selected')
  })

  test.each([
    [['labs/.folder'], 'delete the folder labs?'],
    [['labs/a.scm'], 'delete the folder labs and the file in it?'],
  ])('with %s asks to %s', async (names, question) => {
    await mountWith(...names)
    await pick('labs', 'Delete')
    expect(shown()).toContain(question)
  })
})
