import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { bringBack, UnsavedEdits } from '../../../src/app/web/unsaved-edits'
import { fingerprint } from '../../../src/fs/fs'
import ServerFileSystem from '../../../src/fs/server'
import { FlatFileHistory, ServerHistory } from '../../../src/history'
import { memoryStores } from '../../../server/src/store'
import { SCRATCH_URL, answer } from '../../stubs/file-server'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { FakeLocks } from '../../stubs/locks'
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

describe('UnsavedEdits of several tabs', () => {
  beforeEach(() => {
    installMemoryStorage()
    FakeLocks.install()
  })
  afterEach(() => {
    uninstallMemoryStorage()
    FakeLocks.uninstall()
  })

  /** Opens a tab, which has unsaved edits if there is a `text`. */
  function openTab(text?: string) {
    const unsaved = new UnsavedEdits('ada')
    unsaved.hold()
    if (text !== undefined) unsaved.keep(edits(text))
    return unsaved
  }

  /** Has `tab` deal with what it takes for left over, and says what that was. */
  async function takeEarlier(tab: UnsavedEdits, ms = 0) {
    const taken: string[] = []
    const hadSome = await tab.forEachEarlier(async ({ contents, key }) => {
      await new Promise((resolve) => setTimeout(resolve, ms))
      taken.push(contents)
      tab.drop(key)
    })
    expect(hadSome).toBe(taken.length > 0)
    return taken
  }

  test('those of a tab are left alone until it is gone', async () => {
    const [here, there] = [openTab(), openTab('there')]
    expect(await takeEarlier(here)).toEqual([])
    there.release()
    await Promise.resolve()
    expect(await takeEarlier(here)).toEqual(['there'])
    expect(await takeEarlier(here)).toEqual([])
  })

  test('are dealt with by one of the tabs that find them', async () => {
    for (const text of ['one', 'two']) openTab(text).release()
    await Promise.resolve()
    // By the time that the first gets to the second one, it has been dealt with.
    const taken = await Promise.all([takeEarlier(openTab(), 20), takeEarlier(openTab())])
    expect(taken.map((texts) => texts.length)).toEqual([1, 1])
    expect(taken.flat().sort()).toEqual(['one', 'two'])
  })

  test('are a tab\'s own again when it comes back, once they are not in use', async () => {
    const [here, there] = [openTab(), openTab('there')]
    there.release()
    await Promise.resolve()
    let finish: () => void = () => undefined
    const taking = here.forEachEarlier(() => new Promise((resolve) => { finish = resolve }))
    there.hold()
    finish()
    await taking
    await Promise.resolve()
    expect(await takeEarlier(here)).toEqual([])
    there.release()
    await Promise.resolve()
    expect(await takeEarlier(here)).toEqual(['there'])
  })

  test('are taken for left over where there are no locks', async () => {
    FakeLocks.uninstall()
    openTab('there')
    expect(await takeEarlier(openTab())).toEqual(['there'])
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

  test('asks the server once whether they were saved, however many versions there are', async () => {
    const stores = memoryStores()
    const fetched = vi.fn((input: string | URL, init?: RequestInit) => answer(stores, input, init))
    vi.stubGlobal('fetch', fetched)
    try {
      const [fs, history] = [ServerFileSystem.create(SCRATCH_URL), ServerHistory.create(SCRATCH_URL)]
      for (const contents of ['one', 'three', 'four', 'five', 'six']) {
        await fs.saveFile('a.scm', contents)
        await history.record('a.scm', contents, new Date(), { force: true })
      }
      fetched.mockClear()
      expect(await bringBack({ fs, history }, null, edits('three', 'one'))).toBeNull()
      expect(fetched.mock.calls.filter(([url]) => url.toString().includes('/history/')))
        .toHaveLength(1)
    } finally {
      vi.unstubAllGlobals()
    }
  })

  test('undoing to an older version is an edit like any other', async () => {
    const { fs, history } = await server('two')
    await history.record('a.scm', 'one', new Date())
    expect(await bringBack({ fs, history }, null, edits('one', 'two')))
      .toEqual({ filename: 'a.scm', copy: null })
    expect(await fs.loadFile('a.scm')).toBe('one')
  })
})
