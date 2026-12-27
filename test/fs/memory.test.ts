import { beforeEach, expect, test } from 'vitest'

import { MemoryFileSystem } from '../../src/fs/memory'
import { FlatFileHistory, historyFilename } from '../../src/history/flat-file'

// Files that are only in the page (#915). They follow the rules of the other file systems.

/** The start of a PNG, which is no valid UTF-8. */
const PNG = new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0xff])

let fs: MemoryFileSystem

beforeEach(() => { fs = new MemoryFileSystem() })

const names = async () => (await fs.getFileList()).map(({ name }) => name)

test('has what was saved, as text and as bytes', async () => {
  await fs.saveFile('labs/a.scm', '"é"')
  await fs.saveBytes('cat.png', PNG)
  expect(await fs.loadFile('labs/a.scm')).toBe('"é"')
  expect(new TextDecoder().decode(await fs.loadBytes('labs/a.scm'))).toBe('"é"')
  expect(await fs.loadBytes('cat.png')).toEqual(PNG)
  await fs.saveFile('labs/a.scm', '2')
  expect(await fs.loadFile('labs/a.scm')).toBe('2')
  expect([await fs.fileExists('labs/a.scm'), await fs.fileExists('labs')]).toEqual([true, false])
})

test('lists the files by name, with the first lines of those that are text', async () => {
  await fs.saveFile('b.scm', '1\n2\n3\n4\n5\n6')
  await fs.saveBytes('cat.png', PNG)
  await fs.saveFile('.a.scm.history', '{}')
  await fs.saveFile('a.scm', '')
  expect(await fs.getFileList()).toEqual([
    { name: '.a.scm.history', preview: null, isDirectory: false },
    { name: 'a.scm', preview: '', isDirectory: false },
    { name: 'b.scm', preview: '1\n2\n3\n4\n5', isDirectory: false },
    { name: 'cat.png', preview: null, isDirectory: false },
  ])
})

test('does not change with the bytes that it was given, or gave away', async () => {
  const bytes = PNG.slice()
  await fs.saveBytes('cat.png', bytes)
  bytes[0] = 0
  const loaded = await fs.loadBytes('cat.png')
  loaded[1] = 0
  expect(await fs.loadBytes('cat.png')).toEqual(PNG)
})

test('deletes and renames', async () => {
  await fs.saveFile('a.scm', '1')
  await fs.renameFile('a.scm', 'old/b.scm')
  expect(await names()).toEqual(['old/b.scm'])
  await fs.deleteFile('old/b.scm')
  expect(await names()).toEqual([])
  await expect(fs.loadFile('old/b.scm')).rejects.toThrow('No such file: old/b.scm')
  await expect(fs.renameFile('old/b.scm', 'c.scm')).rejects.toThrow('No such file')
})

test('refuses to read or write a picture as text', async () => {
  await fs.saveBytes('cat.png', PNG)
  await expect(fs.loadFile('cat.png')).rejects.toThrow('cat.png')
  await expect(fs.saveFile('cat.png', 'oops')).rejects.toThrow('cat.png')
  expect(await fs.loadBytes('cat.png')).toEqual(PNG)
})

test('refuses a file that is called like a folder', async () => {
  await fs.saveFile('labs/a.scm', '1')
  await fs.saveFile('notes', '2')
  await expect(fs.saveFile('labs', '3')).rejects.toThrow('There is a folder called labs')
  await expect(fs.renameFile('notes', 'labs')).rejects.toThrow('There is a folder called labs')
  await expect(fs.saveFile('notes/b.scm', '3')).rejects.toThrow('notes is a file, not a folder')
  expect(await names()).toEqual(['labs/a.scm', 'notes'])
})

test('gives the name of a folder away once all its files are deleted', async () => {
  const history = new FlatFileHistory(fs)
  await fs.saveFile('labs/a.scm', '1')
  await history.record('labs/a.scm', '1', new Date(), { force: true })
  await fs.deleteFile('labs/a.scm')
  expect(await names()).toEqual([historyFilename('labs/a.scm')])
  await fs.saveFile('labs', '2')
  expect(await fs.loadFile('labs')).toBe('2')
})
