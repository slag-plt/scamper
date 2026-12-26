import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

// What the browser remembers of each project (#903): its recent files, and the folders
// that are open in the drawer (#570).

const SCRATCH = { id: 'scratch', isScratch: true }
const LAB = { id: 'lab', isScratch: false }

/** Loads the page again, with `project` open. */
async function reload(project = SCRATCH) {
  vi.resetModules()
  const prefs = await import('../../../src/app/web/project-prefs')
  prefs.loadProjectPrefs(project)
  return prefs
}

type Prefs = Awaited<ReturnType<typeof reload>>
const seen = ({ recentFiles, openFolders }: Prefs) =>
  [recentFiles.value, [...openFolders.value]]

beforeEach(() => { installMemoryStorage() })
afterEach(() => { uninstallMemoryStorage() })

test('are the same after a reload', async () => {
  const before = await reload()
  before.setFoldersOpen(['labs', 'old'], true)
  before.setFoldersOpen(['old'], false)
  before.noteRecentFile('a.scm')
  before.noteRecentFile('b.scm')
  before.noteRecentFile('a.scm')
  before.noteRecentFile('.a.scm.history')
  expect(seen(await reload())).toEqual([['a.scm', 'b.scm'], ['labs']])
})

test('only so many files are recent', async () => {
  const prefs = await reload()
  for (const name of 'abcdef') prefs.noteRecentFile(name)
  expect(prefs.recentFiles.value).toEqual(['f', 'e', 'd', 'c', 'b'])
})

test('are not those of another project', async () => {
  const scratch = await reload()
  scratch.noteRecentFile('lab.scm')
  scratch.setFoldersOpen(['labs'], true)
  const lab = await reload(LAB)
  expect(seen(lab)).toEqual([[], []])
  lab.noteRecentFile('main.scm')
  expect(seen(await reload())).toEqual([['lab.scm'], ['labs']])
})

test('what another tab remembers of the project is not forgotten', async () => {
  const here = await reload(LAB)
  const there = await reload(LAB)
  there.noteRecentFile('there.scm')
  here.setFoldersOpen(['labs'], true)
  here.noteRecentFile('here.scm')
  expect(seen(await reload(LAB))).toEqual([['here.scm', 'there.scm'], ['labs']])
})

describe('from before there were projects', () => {
  const OLD = { config: '{"recentFiles":["a.scm"]}', folders: '["labs"]' }

  beforeEach(() => {
    localStorage.setItem('scamper.config', OLD.config)
    localStorage.setItem('scamper.files.openFolders', OLD.folders)
  })

  test('are those of Scratch, and stay for older pages', async () => {
    const scratch = await reload()
    expect(seen(scratch)).toEqual([['a.scm'], ['labs']])
    scratch.setFoldersOpen(['labs'], false)
    scratch.noteRecentFile('b.scm')
    expect(seen(await reload())).toEqual([['b.scm', 'a.scm'], []])
    expect(localStorage.getItem('scamper.config')).toBe(OLD.config)
    expect(localStorage.getItem('scamper.files.openFolders')).toBe(OLD.folders)
  })

  test('are of no other project', async () => {
    expect(seen(await reload(LAB))).toEqual([[], []])
  })
})

test.each(['{', '{"openFolders": 1}', 'null', '[]'])('are none if storage has %s', async (stored) => {
  localStorage.setItem('scamper.project.scratch', stored)
  expect(seen(await reload())).toEqual([[], []])
})

test('are only for as long as the page without storage', async () => {
  uninstallMemoryStorage()
  const prefs = await reload()
  prefs.setFoldersOpen(['labs'], true)
  prefs.noteRecentFile('a.scm')
  expect(seen(prefs)).toEqual([['a.scm'], ['labs']])
})
