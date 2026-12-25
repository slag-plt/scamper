import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import {
  filesInside,
  foldersAround,
  foldersOf,
  isFolder,
  isInside,
  movedWith,
  placesFor,
  treeOf,
  visibleFolders,
} from '../../../src/app/web/folders'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

// #570: which folders there are follows from the names of the files.

const entries = (names: string[]) =>
  names.map((name) => ({ name, preview: null, isDirectory: false }))

const files = entries([
  'notes.txt', 'labs/lab1.scm', 'labs/week 1/data.csv', 'labs 2/lab1.scm',
  'empty/.folder', 'old/.gone.scm.history',
])

test('a folder is there for the files in it, and for those further in', () => {
  expect(visibleFolders(files)).toEqual(['empty', 'labs', 'labs 2', 'labs/week 1'])
  expect(visibleFolders(entries(['a/b/c/d.scm']))).toEqual(['a', 'a/b', 'a/b/c'])
  expect(foldersAround('a/b/c/d.scm')).toEqual(['a/b/c', 'a/b', 'a'])
  expect(foldersAround('d.scm')).toEqual([])
})

test('a folder with only the history of a deleted file is not there', () => {
  expect(isFolder('old', files)).toBe(false)
  // Someone who looks at hidden files sees the history, so has to see the folder.
  expect(foldersOf(files)).toContain('old')
})

test('a name is that of a folder only if all of it is', () => {
  expect(['labs', 'labs/week 1', 'lab', 'week 1', 'notes.txt'].filter((n) => isFolder(n, files)))
    .toEqual(['labs', 'labs/week 1'])
  expect(isInside('labs 2/lab1.scm', 'labs')).toBe(false)
  expect(isInside('labs/week 1/data.csv', 'labs')).toBe(true)
  expect(isInside('notes.txt', '')).toBe(true)
})

test('each file and folder is in the tree once, in the order given', () => {
  const shown = entries(['z.scm', 'a.scm', 'labs/week 1/data.csv', 'labs/lab1.scm'])
  const tree = treeOf(shown, ['empty', 'labs', 'labs/week 1'])
  expect(tree).toMatchObject({
    name: '',
    files: [{ name: 'z.scm' }, { name: 'a.scm' }],
    folders: [
      { name: 'empty', files: [], folders: [] },
      {
        name: 'labs',
        files: [{ name: 'labs/lab1.scm' }],
        folders: [{ name: 'labs/week 1', files: [{ name: 'labs/week 1/data.csv' }] }],
      },
    ],
  })
})

test('a file can move to every folder but its own', () => {
  const folders = ['labs', 'labs/week 1', 'old']
  expect(placesFor({ kind: 'file', name: 'labs/lab1.scm' }, folders)).toEqual(['', 'labs/week 1', 'old'])
  expect(placesFor({ kind: 'file', name: 'notes.txt' }, folders)).toEqual(folders)
  expect(placesFor({ kind: 'file', name: 'notes.txt' }, [])).toEqual([])
})

test('a folder cannot move into itself', () => {
  const folders = ['labs', 'labs 2', 'labs/week 1', 'labs/week 1/more']
  expect(placesFor({ kind: 'folder', name: 'labs' }, folders)).toEqual(['labs 2'])
  expect(placesFor({ kind: 'folder', name: 'labs/week 1' }, folders)).toEqual(['', 'labs 2'])
})

test('what moves with a folder is all but histories, which follow their files', () => {
  const inside = entries(['labs/.folder', 'labs/.lab1.scm.history', 'labs/lab1.scm', 'labs/a/.folder', 'x.scm'])
  // The files that keep a folder go last: it is there until the others are done.
  expect(filesInside('labs', inside).map((f) => f.name))
    .toEqual(['labs/lab1.scm', 'labs/.folder', 'labs/a/.folder'])
  expect(movedWith('labs/a/b.scm', 'labs', 'old/labs')).toBe('old/labs/a/b.scm')
  expect(movedWith('labs/a/b.scm', 'labs/a', '')).toBe('b.scm')
})

describe('the open folders', () => {
  beforeEach(() => {
    installMemoryStorage()
    vi.resetModules()
  })
  afterEach(uninstallMemoryStorage)

  const prefs = () => import('../../../src/app/web/file-prefs')

  test('are the same after a reload', async () => {
    const before = await prefs()
    before.setFoldersOpen(['labs', 'old'], true)
    before.setFoldersOpen(['old'], false)
    vi.resetModules()
    expect([...(await prefs()).openFolders.value]).toEqual(['labs'])
  })

  test.each(['{', '{"a": 1}', 'null'])('are none if storage has %s', async (stored) => {
    localStorage.setItem('scamper.files.openFolders', stored)
    expect((await prefs()).openFolders.value.size).toBe(0)
  })
})
