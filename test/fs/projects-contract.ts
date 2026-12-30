import { beforeEach, expect, test } from 'vitest'

import type { Backend } from '../../src/fs'
import { isHiddenName } from '../../src/fs/fs'
import type { ProjectEntry, Projects } from '../../src/fs/projects'
import { required } from '../dom'

/**
 * What the projects of the browser and those of an account have in common (#903): the
 * rest of the IDE does not know which of the two it has.
 * @param start makes the projects of someone who has not used Scamper before
 */
export function testProjects(start: () => Projects) {
  let projects: Projects
  let scratch: Backend

  beforeEach(async () => {
    projects = start()
    scratch = await projects.openScratch()
  })

  const open = async (id: string) => required(await projects.open(id), 'the project')

  const find = async (id: string) =>
    required((await projects.list()).find((entry) => entry.id === id), 'the project')

  /** @returns every file of the user's, with what is in it */
  async function filesOf({ fs }: Backend): Promise<Record<string, string>> {
    const names = (await fs.getFileList()).filter((entry) => !entry.isDirectory)
      .map(({ name }) => name).filter((name) => !isHiddenName(name))
    return Object.fromEntries(await Promise.all(names.map(async (name) =>
      [name, new TextDecoder().decode(await fs.loadBytes(name))] as const)))
  }

  const versionsOf = async ({ history }: Backend, name: string) => {
    const { snapshots } = await history.index(name)
    return Promise.all(snapshots.map(({ id }) => history.read(name, id)))
  }

  test('there is always Scratch', async () => {
    const [entry, ...others] = await projects.list()
    expect(entry).toMatchObject({ name: 'Scratch', isScratch: true, role: 'owner', isArchived: false })
    expect(others).toEqual([])
    expect(scratch.project).toMatchObject({ id: entry.id, name: 'Scratch', isScratch: true })
    expect((await open(entry.id)).project).toMatchObject({ id: entry.id, isScratch: true })
  })

  test('a new one is empty, and has files of its own', async () => {
    const id = await projects.create('lab 3')
    const lab = await open(id)
    expect(lab.project).toMatchObject({ id, name: 'lab 3', role: 'owner', isScratch: false })
    expect(await filesOf(lab)).toEqual({})

    await scratch.fs.saveFile('labs/lab.scm', 'in Scratch')
    await scratch.history.record('labs/lab.scm', 'in Scratch', new Date())
    await lab.fs.saveFile('labs/lab.scm', 'in lab 3')
    expect(await filesOf(scratch)).toEqual({ 'labs/lab.scm': 'in Scratch' })
    expect(await filesOf(await open(id))).toEqual({ 'labs/lab.scm': 'in lab 3' })
    expect(await versionsOf(lab, 'labs/lab.scm')).not.toContain('in Scratch')
  })

  test('one is found by its id, as it is in the list', async () => {
    // An empty Scratch says that it was changed just now, which is not the same twice.
    await scratch.fs.saveFile('main.scm', '1')
    const id = await projects.create('lab 3')
    await projects.setArchived(id, true)
    for (const each of [id, scratch.project?.id ?? '']) {
      expect(await projects.find(each)).toEqual(await find(each))
    }
    await projects.remove(id)
    expect(await projects.find(id)).toBeUndefined()
  })

  test('two can have the same name', async () => {
    const ids = [await projects.create('lab'), await projects.create('lab')]
    expect(new Set(ids).size).toBe(2)
    expect((await projects.list()).map(({ name }) => name).sort())
      .toEqual(['Scratch', 'lab', 'lab'])
  })

  test('the one that was changed last is the first in the list', async () => {
    const wait = () => new Promise((resolve) => setTimeout(resolve, 20))
    await scratch.fs.saveFile('a.scm', '')
    await wait()
    const older = await projects.create('older')
    await wait()
    await projects.create('newer')
    const names = async () => (await projects.list()).map(({ name }) => name)
    expect(await names()).toEqual(['newer', 'older', 'Scratch'])
    await wait()
    await (await open(older)).fs.saveFile('b.scm', '')
    expect(await names()).toEqual(['older', 'newer', 'Scratch'])
  })

  test('can be renamed and archived, with the files as they are', async () => {
    const id = await projects.create('lab')
    // Which is when it was made, since it has no files yet.
    const { changedAt } = required(await find(id), 'the project')
    await projects.rename(id, 'lab 4')
    expect(await find(id)).toMatchObject({ name: 'lab 4', changedAt })
    await (await open(id)).fs.saveFile('a.scm', '1')
    await projects.rename(id, 'lab / 4')
    await projects.setArchived(id, true)
    expect(await find(id)).toMatchObject({ name: 'lab / 4', isArchived: true })
    expect((await open(id)).project?.name).toBe('lab / 4')
    expect(await filesOf(await open(id))).toEqual({ 'a.scm': '1' })
    await projects.rename(id, 'lab 5')
    expect(await find(id)).toMatchObject({ name: 'lab 5', isArchived: true })
    await projects.setArchived(id, false)
    expect(await find(id)).toMatchObject({ name: 'lab 5', isArchived: false })
  })

  test('one that is deleted is gone, and no other', async () => {
    const [id, other] = [await projects.create('lab'), await projects.create('other')]
    await (await open(id)).fs.saveFile('a.scm', '1')
    await projects.remove(id)
    expect(await projects.open(id)).toBeUndefined()
    expect((await projects.list()).map((entry) => entry.id)).not.toContain(id)
    expect((await open(other)).project?.name).toBe('other')
  })

  test('Scratch stays as it is', async () => {
    const { id } = required(scratch.project, 'a project')
    const refusal = 'That cannot be done to a Scratch project'
    await expect(projects.rename(id, 'mine')).rejects.toThrow(refusal)
    await expect(projects.setArchived(id, true)).rejects.toThrow(refusal)
    await expect(projects.remove(id)).rejects.toThrow(refusal)
    expect((await projects.list()).map(({ name }) => name)).toEqual(['Scratch'])
  })

  test.each(['nowhere', '..', 'a/b', ''])('there is none with the id "%s"', async (id) => {
    expect(await projects.open(id)).toBeUndefined()
    if (id !== 'nowhere') return
    const changes: (() => Promise<unknown>)[] = [
      () => projects.rename(id, 'mine'),
      () => projects.setArchived(id, true),
      () => projects.remove(id),
      () => projects.copyFiles(id, { project: id, folder: '', names: [] }),
      () => projects.create('lab', { project: id, folder: '', names: [] }),
    ]
    for (const change of changes) await expect(change()).rejects.toThrow('No such project')
  })

  // ---------- files from one to another ----------

  const idOf = ({ project }: Backend) => required(project, 'a project').id
  const picture = new Uint8Array([0x89, 0x50, 0xff, 0x00])

  test('one can be made from files, without the folder in front', async () => {
    await scratch.fs.saveBytes('labs/a.png', picture)
    for (const name of ['labs/helper.scm', 'labs/more/b.scm', 'top.scm', 'other.scm']) {
      await scratch.fs.saveFile(name, `; ${name}`)
    }
    const names = ['labs/a.png', 'labs/helper.scm', 'labs/more/b.scm', 'top.scm']
    const lab = await open(await projects.create('lab', { project: idOf(scratch), folder: 'labs', names }))
    expect(Object.keys(await filesOf(lab)).sort())
      .toEqual(['a.png', 'helper.scm', 'more/b.scm', 'top.scm'])
    expect(await lab.fs.loadBytes('a.png')).toEqual(picture)
    expect(await lab.fs.loadFile('more/b.scm')).toBe('; labs/more/b.scm')
    expect(Object.keys(await filesOf(scratch))).toHaveLength(5)
  })

  test('a file moves into a new one with its history, and a copy has none', async () => {
    for (const name of ['labs/lab.scm', 'labs/helper.scm']) {
      await scratch.fs.saveFile(name, 'now')
      await scratch.history.record(name, 'before', new Date(), { force: true })
    }
    const lab = await open(await projects.create('lab', {
      project: idOf(scratch), folder: 'labs', names: ['labs/helper.scm'], move: 'labs/lab.scm',
    }))
    expect(await filesOf(lab)).toEqual({ 'lab.scm': 'now', 'helper.scm': 'now' })
    expect(await versionsOf(lab, 'lab.scm')).toContain('before')
    expect(await versionsOf(lab, 'helper.scm')).toEqual([])
    expect(await filesOf(scratch)).toEqual({ 'labs/helper.scm': 'now' })
    expect(await versionsOf(scratch, 'labs/lab.scm')).toEqual([])
    expect(await versionsOf(scratch, 'labs/helper.scm')).toContain('before')
  })

  test('none is made if one of its files is missing', async () => {
    await scratch.fs.saveFile('lab.scm', '1')
    await expect(projects.create('lab', {
      project: idOf(scratch), folder: '', names: ['lab.scm', 'gone.scm'],
    })).rejects.toThrow('No such file: gone.scm')
    expect((await projects.list()).map((entry: ProjectEntry) => entry.name)).toEqual(['Scratch'])
  })

  test('nor if a file cannot move, which stays where it is', async () => {
    for (const name of ['lab.scm', 'labs/lab.scm']) await scratch.fs.saveFile(name, name)
    await expect(projects.create('lab', {
      project: idOf(scratch), folder: 'labs', names: ['lab.scm'], move: 'labs/lab.scm',
    })).rejects.toThrow('There is a file called lab.scm already')
    expect(await filesOf(scratch)).toEqual({ 'lab.scm': 'lab.scm', 'labs/lab.scm': 'labs/lab.scm' })
    expect(await projects.list()).toHaveLength(1)
  })

  test('files are copied into one that is there, unless a name is taken', async () => {
    const id = await projects.create('lab')
    const lab = await open(id)
    await lab.fs.saveFile('b.scm', 'theirs')
    for (const name of ['a.scm', 'b.scm', 'c.scm']) await scratch.fs.saveFile(name, 'mine')
    const copy = (...names: string[]) =>
      projects.copyFiles(id, { project: idOf(scratch), folder: '', names })
    await expect(copy('a.scm', 'b.scm', 'c.scm'))
      .rejects.toThrow('There is a file called b.scm already')
    expect(await filesOf(await open(id))).toEqual({ 'b.scm': 'theirs' })
    await copy('a.scm', 'c.scm')
    expect(await filesOf(await open(id))).toEqual({ 'a.scm': 'mine', 'b.scm': 'theirs', 'c.scm': 'mine' })
  })
}
