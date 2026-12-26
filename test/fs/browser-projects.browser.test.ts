import { beforeEach, describe, expect, test } from 'vitest'

import { BrowserProjects } from '../../src/fs/browser-projects'
import OPFSFileSystem from '../../src/fs/opfs'
import { required } from '../dom'
import { testProjects } from './projects-contract'

// The projects in the browser (#903), in real storage.

const DIRECTORY = '.scamper-projects-do-not-delete'

/** Empties the origin's storage, which persists between tests in one browser. */
beforeEach(async () => {
  const root = await navigator.storage.getDirectory()
  for await (const name of (root as unknown as { keys: () => AsyncIterable<string> }).keys()) {
    await root.removeEntry(name, { recursive: true }).catch(() => undefined)
  }
})

describe('the projects of the browser', () => {
  testProjects(() => new BrowserProjects())
})

test('the files from before there were projects are in Scratch', async () => {
  const before = await OPFSFileSystem.create()
  await before.saveFile('labs/lab.scm', '1')
  const { fs } = await new BrowserProjects().openScratch()
  expect(await fs.loadFile('labs/lab.scm')).toBe('1')
  // And what is saved there now is where older pages look.
  await fs.saveFile('labs/lab.scm', '2')
  expect(await before.loadFile('labs/lab.scm')).toBe('2')
})

test('an older page sees nothing of the others but one directory', async () => {
  const projects = new BrowserProjects()
  const id = await projects.create('lab')
  await required(await projects.open(id), 'the project').fs.saveFile('lab.scm', '1')
  const entries = await (await OPFSFileSystem.create()).getFileList()
  expect(entries).toEqual([{ name: DIRECTORY, preview: null, isDirectory: true }])
})

test('opening one that is not there does not make it', async () => {
  const projects = new BrowserProjects()
  expect(await projects.open(crypto.randomUUID())).toBeUndefined()
  expect(await (await OPFSFileSystem.create()).getDirectories()).toEqual([])
})

test('one without a name, as after a crash, is there all the same', async () => {
  const projects = new BrowserProjects()
  const id = await projects.create('lab')
  const files = await OPFSFileSystem.create([DIRECTORY, id])
  await files.saveFile('lab.scm', '1')
  for (const spoil of [() => files.saveFile('.project', '{'), () => files.deleteFile('.project')]) {
    await spoil()
    expect((await projects.list()).find((entry) => entry.id === id)?.name).toBe('Unnamed project')
    expect(await required(await projects.open(id), 'the project').fs.loadFile('lab.scm')).toBe('1')
  }
  await projects.rename(id, 'lab again')
  expect((await projects.open(id))?.project?.name).toBe('lab again')
})

test('renaming an empty one is no change to its files', async () => {
  const projects = new BrowserProjects()
  const id = await projects.create('lab')
  const changedAt = async () => (await projects.list()).find((entry) => entry.id === id)?.changedAt
  const before = await changedAt()
  await new Promise((resolve) => setTimeout(resolve, 20))
  await projects.rename(id, 'lab 2')
  expect(await changedAt()).toBe(before)
})

// Autosave does that right after each save, and the browser then refuses to delete it.
test('a file moves while its history is being written', async () => {
  const projects = new BrowserProjects()
  const { fs, history } = await projects.openScratch()
  await fs.saveFile('lab.scm', 'mine')
  await history.record('lab.scm', 'before', new Date(), { force: true })
  const root = await navigator.storage.getDirectory()
  const writing = await (await root.getFileHandle('.lab.scm.history')).createWritable()
  const id = await projects.create('lab', {
    project: 'scratch', folder: '', names: [], move: 'lab.scm',
  })
  await writing.close()
  const lab = required(await projects.open(id), 'the project')
  expect(await lab.fs.loadFile('lab.scm')).toBe('mine')
  expect((await lab.history.index('lab.scm')).snapshots).toHaveLength(1)
  expect(await fs.fileExists('lab.scm')).toBe(false)
})
