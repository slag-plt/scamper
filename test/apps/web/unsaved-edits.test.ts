import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { bringBack, UnsavedEdits } from '../../../src/app/web/unsaved-edits'
import { fingerprint } from '../../../src/fs/fs'
import { FlatFileHistory } from '../../../src/history'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

const edits = (contents: string, ...seen: string[]) =>
  ({ filename: 'a.scm', contents, seen: seen.map(fingerprint) })

describe('UnsavedEdits', () => {
  beforeEach(() => { installMemoryStorage() })
  afterEach(() => {
    vi.restoreAllMocks()
    uninstallMemoryStorage()
  })

  const texts = (unsaved: UnsavedEdits) => unsaved.earlier().map((e) => e.contents)

  test('keeps the edits of each visit apart, and lists them oldest first', () => {
    const second = new UnsavedEdits('ada', '2')
    second.keep(edits('second'))
    const first = new UnsavedEdits('ada', '1')
    first.keep(edits('first, older'))
    first.keep(edits('first'))
    expect(texts(first)).toEqual(['second'])

    const third = new UnsavedEdits('ada', '3')
    expect(texts(third)).toEqual(['first', 'second'])
    third.drop()
    expect(texts(third)).toEqual(['first', 'second'])
    third.drop(third.earlier()[0].key)
    expect(texts(third)).toEqual(['second'])
  })

  test('keeps the edits of each account apart', () => {
    new UnsavedEdits('ada', '1').keep(edits('hers'))
    expect(texts(new UnsavedEdits('grace', '2'))).toEqual([])
    expect(texts(new UnsavedEdits('ad', '2'))).toEqual([])
  })

  // The files page clears every key that starts so, as the IDE's settings.
  test('is not one of the settings', () => {
    new UnsavedEdits('ada', '1').keep(edits('hers'))
    expect(localStorage.key(0)).not.toMatch(/^scamper\./)
  })

  test('does without storage that is full or not allowed', () => {
    const unsaved = new UnsavedEdits('ada', '1')
    vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('full') })
    unsaved.keep(edits('hers'))
    uninstallMemoryStorage()
    unsaved.keep(edits('hers'))
    unsaved.drop()
    expect(unsaved.earlier()).toEqual([])
  })
})

describe('bringBack', () => {
  async function server(contents?: string) {
    const fs = new MockFileSystem()
    if (contents !== undefined) await fs.saveFile('a.scm', contents)
    return { fs, history: new FlatFileHistory(fs) }
  }

  test.each([
    ['is as it was', 'one', 'a.scm'],
    // Its reply was lost, but it got there.
    ['has an earlier save of these edits', 'two', 'a.scm'],
    ['is gone', undefined, 'a.scm'],
    ['was changed elsewhere', 'theirs', 'a (from this browser).scm'],
  ])('saves the edits if the file %s', async (_, contents, savedAs) => {
    const { fs, history } = await server(contents)
    expect(await bringBack({ fs, history }, null, edits('three', 'one', 'two')))
      .toEqual({ filename: 'a.scm', copy: savedAs === 'a.scm' ? null : savedAs })
    expect(await fs.loadFile(savedAs)).toBe('three')
    const { snapshots } = await history.index(savedAs)
    expect(await history.read(savedAs, snapshots[0].id)).toBe('three')
  })

  test('does nothing if the file has them already', async () => {
    const { fs, history } = await server('three')
    const save = vi.spyOn(fs, 'saveFile')
    expect(await bringBack({ fs, history }, null, edits('three', 'one'))).toBeNull()
    expect(save).not.toHaveBeenCalled()
  })

  // The last save of a page that closes often works, but the page never hears of
  // it. The student may have gone on at another computer since.
  test.each([['changed', 'four'], ['deleted', undefined]])(
    'does nothing if they were saved, and then the file was %s', async (_, contents) => {
      const { fs, history } = await server('three')
      await history.record('a.scm', 'three', new Date())
      if (contents === undefined) await fs.deleteFile('a.scm')
      else await fs.saveFile('a.scm', contents)
      expect(await bringBack({ fs, history }, null, edits('three', 'one'))).toBeNull()
      expect(await fs.fileExists('a (from this browser).scm')).toBe(false)
      expect(await fs.fileExists('a.scm')).toBe(contents !== undefined)
    })

  test('undoing to an older version is an edit like any other', async () => {
    const { fs, history } = await server('two')
    await history.record('a.scm', 'one', new Date())
    expect(await bringBack({ fs, history }, null, edits('one', 'two')))
      .toEqual({ filename: 'a.scm', copy: null })
    expect(await fs.loadFile('a.scm')).toBe('one')
  })
})
