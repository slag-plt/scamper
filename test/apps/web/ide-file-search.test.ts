import { flushPromises, mount } from '@vue/test-utils'
import {
  findByRole,
  fireEvent,
  getByRole,
  queryAllByRole,
  queryByRole,
} from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import { setShowHiddenFiles } from '../../../src/app/web/file-prefs'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import { required } from '../../dom'
import { mockEditorHandle } from '../../stubs/mock-editor-handle'
import { MockFileSystem } from '../../stubs/mock-file-system'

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

const FILES = {
  'lab.scm': '; the lab\n(define shout (lambda (s) s))\n(shout "a")',
  'notes.txt': 'Remember to Shout.',
  'other.scm': '(display "other")',
  'shout.scm': '(display "hi")',
}

const mountIde = () => mount(IdeApp, { attachTo: document.body })

describe('searching the file drawer (#832)', () => {
  let fs: MockFileSystem
  let wrapper: ReturnType<typeof mountIde>

  beforeEach(async () => {
    localStorage.clear()
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
    for (const [name, contents] of Object.entries(FILES)) {
      await fs.saveFile(name, contents)
    }
    wrapper = mountIde()
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
    await open('Open other.scm')
  })

  afterEach(() => {
    wrapper.unmount()
    setShowHiddenFiles(false)
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  const field = () =>
    getByRole<HTMLInputElement>(document.body, 'searchbox', { name: 'Search files' })

  /** The rows of the drawer, by what a screen reader calls each. */
  const rows = () =>
    queryAllByRole(
      required(document.querySelector<HTMLElement>('.file-drawer'), 'the drawer'),
      'button',
      { name: /^Open / },
    ).map((row) => row.getAttribute('aria-label'))

  const status = () =>
    getByRole(document.body, 'search').querySelector('[role="status"]')?.textContent.trim()

  async function open(name: string | RegExp) {
    getByRole(document.body, 'button', { name }).click()
    await flushPromises()
  }

  async function type(into: HTMLElement, value: string) {
    fireEvent.input(into, { target: { value } })
    await flushPromises()
  }

  async function search(text: string) {
    field().focus()
    await type(field(), text)
  }

  const everything = Object.keys(FILES).map((name) => `Open ${name}`)

  test('lists the files with the text in their name or contents', async () => {
    expect(rows()).toEqual(everything)
    expect(status()).toBe('')

    await search('SHOUT')
    expect(rows()).toEqual([
      'Open lab.scm at line 2: (define shout (lambda (s) s))',
      'Open notes.txt at line 1: Remember to Shout.',
      'Open shout.scm',
    ])
    expect(status()).toBe('3 of 4 files')

    await search('nowhere')
    expect(rows()).toEqual([])
    expect(status()).toBe('No files match.')
  })

  test('the field has an icon until there is something to clear', async () => {
    expect(field().placeholder).toBe('')
    expect(queryByRole(document.body, 'button', { name: 'Clear search' })).toBeNull()
    expect(document.querySelector('.search-icon')).not.toBeNull()

    await search('shout')
    expect(document.querySelector('.search-icon')).toBeNull()
    field().blur()
    await open('Clear search')
    expect(field().value).toBe('')
    expect(document.activeElement).toBe(field())
    expect(rows()).toEqual(everything)
  })

  test('Esc clears the search', async () => {
    await search('shout')
    fireEvent.keyDown(field(), { key: 'Escape' })
    await flushPromises()
    expect(field().value).toBe('')
    expect(rows()).toEqual(everything)
  })

  test('a file found by its contents opens at the match', async () => {
    await search('shout')
    await open(/^Open lab\.scm/)
    const { from, to } = mockEditorHandle.selection ?? { from: 0, to: 0 }
    expect(FILES['lab.scm'].slice(from, to)).toBe('shout')
    expect(from).toBe(FILES['lab.scm'].indexOf('shout'))
    // It is a result, so the search stays.
    expect(rows()).toHaveLength(3)
  })

  test('a file found by its name opens as usual', async () => {
    await search('shout')
    await open('Open shout.scm')
    expect(mockEditorHandle.adapter?.getDoc()).toBe(FILES['shout.scm'])
    expect(mockEditorHandle.selection).toBeNull()
  })

  test('a match in the open file is found as edited, and does not reload it', async () => {
    const edited = '(display "other")\n(display "brand new")'
    await type(getByRole(document.body, 'textbox', { name: 'Source code' }), edited)
    await search('brand')
    expect(rows()).toEqual(['Open other.scm at line 2: (display "brand new")'])

    const load = vi.spyOn(fs, 'loadFile')
    await open(/^Open other\.scm/)
    expect(load).not.toHaveBeenCalled()
    expect(mockEditorHandle.adapter?.getDoc()).toBe(edited)
    expect(mockEditorHandle.selection).toEqual({ from: 28, to: 33 })
  })

  test('a match that has been edited away goes from the drawer', async () => {
    await search('shout')
    await open(/^Open lab\.scm/)
    mockEditorHandle.selection = null
    await type(getByRole(document.body, 'textbox', { name: 'Source code' }), '(gone)')
    await open(/^Open lab\.scm/)
    expect(mockEditorHandle.selection).toBeNull()
    expect(rows()).toEqual(['Open notes.txt at line 1: Remember to Shout.', 'Open shout.scm'])
  })

  test('a search reads each file once, until the field is come back to', async () => {
    const load = vi.spyOn(fs, 'loadFile')
    const read = () => load.mock.calls.map(([name]) => name).sort()

    // The open file is not among them: it is read from the editor.
    await search('s')
    await search('sh')
    expect(read()).toEqual(['lab.scm', 'notes.txt', 'shout.scm'])

    // Opening one reads it, and the one left, whose edits are saved by now.
    load.mockClear()
    await open('Open shout.scm')
    expect(read()).toEqual(['other.scm', 'shout.scm'])

    // Something else may have changed a file meanwhile.
    await fs.saveFile('notes.txt', 'Nothing here.')
    load.mockClear()
    field().blur()
    field().focus()
    await flushPromises()
    expect(read()).toEqual(['lab.scm', 'notes.txt', 'other.scm'])
    await search('shout')
    expect(rows()).not.toContain('Open notes.txt at line 1: Remember to Shout.')
  })

  test('nothing is read without a search', async () => {
    const load = vi.spyOn(fs, 'loadFile')
    field().focus()
    await search('  ')
    expect(load).not.toHaveBeenCalled()
    expect(rows()).toEqual(everything)
  })

  test('a file that cannot be read is searched by name, and said to be', async () => {
    const load = fs.loadFile.bind(fs)
    vi.spyOn(fs, 'loadFile').mockImplementation((name) =>
      name === 'lab.scm' ? Promise.reject(new Error('gone')) : load(name),
    )
    await search('shout')
    expect(rows()).toEqual(['Open notes.txt at line 1: Remember to Shout.', 'Open shout.scm'])
    expect(status()).toContain('1 file could not be read, so only its name was searched.')

    await search('lab')
    expect(rows()).toEqual(['Open lab.scm'])
  })

  test('an answer that comes after the search has ended is ignored', async () => {
    let answer: (text: string) => void = () => undefined
    const load = fs.loadFile.bind(fs)
    const spy = vi.spyOn(fs, 'loadFile').mockImplementation((name) =>
      name === 'lab.scm'
        ? new Promise((resolve) => { answer = resolve })
        : load(name),
    )
    await search('zebra')
    expect(status()).toBe('Searching…')
    const late = answer
    // Still so with something to show, rather than a count that is not final.
    await search('shout')
    expect(rows()).toContain('Open shout.scm')
    expect(status()).toBe('Searching…')
    await search('')
    spy.mockRestore()
    await search('zebra')
    late('zebra')
    await flushPromises()
    expect(status()).toBe('No files match.')
  })

  test('images and hidden files are searched by name only', async () => {
    await fs.saveBytes('shout.png', new TextEncoder().encode('zebra'))
    await fs.saveFile('.lab.scm.history', 'zebra')
    setShowHiddenFiles(true)
    await flushPromises()
    const load = vi.spyOn(fs, 'loadFile')
    await search('zebra')
    expect(rows()).toEqual([])
    expect(status()).toBe('No files match.')
    expect(load).not.toHaveBeenCalledWith('.lab.scm.history')
    await search('shout')
    expect(rows()).toContain('Open shout.png')
  })

  test.each([
    ['fresh.scm', ''],
    ['lab-2.scm', 'lab'],
  ])('after creating %s, the search is "%s"', async (created, left) => {
    await search('lab')
    expect(rows()).toEqual(['Open lab.scm'])
    getByRole(document.body, 'button', { name: 'Create file' }).click()
    const dialog = await findByRole(document.body, 'dialog', { name: 'New file' })
    await type(getByRole(dialog, 'textbox'), created)
    getByRole(dialog, 'button', { name: 'OK' }).click()
    await flushPromises()
    expect(field().value).toBe(left)
    expect(rows()).toContain(`Open ${created}`)
  })
})
