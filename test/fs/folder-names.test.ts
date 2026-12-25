import { mkdtemp, readFile, rm } from 'node:fs/promises'
import { tmpdir } from 'node:os'
import path from 'node:path'
import { afterEach, beforeEach, describe, expect, test } from 'vitest'
import {
  baseName,
  extensionOf,
  folderOf,
  isHiddenName,
  nameIn,
  refuseNameClash,
  resolveName,
} from '../../src/fs/fs'
import NodeFileSystem from '../../src/fs/node'
import { fromStoredName, toStoredName } from '../../src/fs/opfs-names'
import { problemWithName } from '../../src/app/web/file-names'
import { FlatFileHistory, fileOfHistory, historyFilename } from '../../src/history/flat-file'
import { MockFileSystem } from '../stubs/mock-file-system'

// #570: a folder is a part of the names of its files.

describe('the parts of a name', () => {
  test.each([
    ['lab1.scm', '', 'lab1.scm'],
    ['labs/lab1.scm', 'labs', 'lab1.scm'],
    ['labs/week 1/lab1.scm', 'labs/week 1', 'lab1.scm'],
  ])('%s', (name, folder, base) => {
    expect(folderOf(name)).toBe(folder)
    expect(baseName(name)).toBe(base)
    expect(nameIn(folder, base)).toBe(name)
  })

  test('what kind of file it is goes by its own name', () => {
    expect(isHiddenName('labs/.lab1.scm.history')).toBe(true)
    expect(isHiddenName('labs/lab1.scm')).toBe(false)
    expect(extensionOf('labs.v2/notes')).toBe('')
    expect(extensionOf('labs.v2/cat.PNG')).toBe('png')
  })
})

describe('resolveName', () => {
  test.each([
    ['', 'a.scm', 'a.scm'],
    ['labs', 'a.scm', 'labs/a.scm'],
    ['labs', 'data/a.csv', 'labs/data/a.csv'],
    ['labs', './data//a.csv', 'labs/data/a.csv'],
    ['labs', 'data/../a.scm', 'labs/a.scm'],
    ['labs', '..a.scm', 'labs/..a.scm'],
  ])('in "%s", "%s" is "%s"', (folder, name, full) => {
    expect(resolveName(folder, name)).toBe(full)
  })

  test.each(['', '.', 'data/..'])('takes "%s" for the folder, so for no file', (name) => {
    expect(resolveName('labs', name)).toBe('labs')
    expect(resolveName('', name)).toBe('')
  })

  test.each(['../a.scm', 'data/../../a.scm', '../labs/a.scm', '..', '/a.scm', '/labs/a.scm'])(
    'refuses "%s", which goes out of the folder', (name) => {
      expect(resolveName('labs', name)).toBeNull()
      expect(resolveName('', name)).toBeNull()
    })
})

describe('the names of files in browser storage', () => {
  const names = [
    'lab1.scm', 'labs/lab1.scm', 'a/b/c', 'labs%2Flab1.scm', 'a%252Fb', 'a%25/b', 'a%/2F',
    '100%.scm', 'my%20lab.scm', '%2F/%2F', '%252F%2F/',
  ]

  test.each(names)('%s comes back as it was', (name) => {
    const stored = toStoredName(name)
    expect(stored).not.toContain('/')
    expect(fromStoredName(stored)).toBe(name)
  })

  test('are all different', () => {
    expect(new Set(names.map(toStoredName)).size).toBe(names.length)
  })

  test('are as they were for a file from before there were folders', () => {
    expect(toStoredName('my%20lab 1.scm')).toBe('my%20lab 1.scm')
  })
})

describe('names that a student types', () => {
  test('have no slash', () => {
    expect(problemWithName('labs/lab1.scm')).toContain('slash')
    expect(problemWithName('..')).toContain('cannot be called')
    expect(problemWithName('lab1.scm')).toBeNull()
    expect(problemWithName('a/b', 'folder')).toBe('A folder name cannot have a slash (/) in it.')
  })
})

describe('the history of a file in a folder', () => {
  test('is beside it, and hidden', () => {
    expect(historyFilename('labs/lab1.scm')).toBe('labs/.lab1.scm.history')
    expect(fileOfHistory('labs/.lab1.scm.history')).toBe('labs/lab1.scm')
    expect(fileOfHistory('labs/lab1.scm')).toBeNull()
  })

  test('follows it to another folder', async () => {
    const history = new FlatFileHistory(new MockFileSystem())
    await history.record('labs/lab1.scm', '1', new Date(), { force: true })
    await history.rename('labs/lab1.scm', 'old/lab1.scm')
    expect((await history.list()).map((f) => f.filename)).toEqual(['old/lab1.scm'])
    expect((await history.index('old/lab1.scm')).snapshots).toHaveLength(1)
  })
})

// The zip of all files could not be unpacked, nor a folder copied to a computer.
describe('a new file cannot have a name', () => {
  const names = ['labs/week 1/lab1.scm', 'notes.txt']

  test.each(['labs', 'labs/week 1'])('that a folder has: %s', (name) => {
    expect(() => { refuseNameClash(name, names) }).toThrow(`There is a folder called ${name}`)
  })

  test('in a folder that is a file', () => {
    expect(() => { refuseNameClash('notes.txt/a/b.scm', names) })
      .toThrow('notes.txt is a file, not a folder')
  })

  test('for any other reason', () => {
    for (const name of ['lab', 'labs 2', 'labs/week', 'notes.txt', 'notes', 'labs/notes.txt']) {
      expect(() => { refuseNameClash(name, names) }).not.toThrow()
    }
  })
})

describe('folders on the command line', () => {
  let root: string

  beforeEach(async () => {
    root = await mkdtemp(path.join(tmpdir(), 'scamper-570-'))
  })

  afterEach(async () => {
    await rm(root, { recursive: true, force: true })
  })

  test('are made for the files in them, as in the browser', async () => {
    const fs = await NodeFileSystem.create(root)
    await fs.saveFile('labs/week 1/lab1.scm', '1')
    await fs.saveBytes('labs/cat.png', new Uint8Array([1]))
    await fs.renameFile('labs/week 1/lab1.scm', 'old/lab1.scm')

    expect(await readFile(path.join(root, 'old', 'lab1.scm'), 'utf-8')).toBe('1')
    expect((await fs.getFileList()).filter((f) => !f.isDirectory)).toEqual([
      { name: 'labs/cat.png', preview: null, isDirectory: false },
      { name: 'old/lab1.scm', preview: '1', isDirectory: false },
    ])
  })
})
