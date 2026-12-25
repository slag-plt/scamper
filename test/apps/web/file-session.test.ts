import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { isHiddenName, type FileEntry, type FS } from '../../../src/fs/fs'
import {
  FileSession,
  UnsavedEditsError,
  type FileSessionOptions,
} from '../../../src/app/web/file-session'
import {
  FlatFileHistory,
  historyFilename,
} from '../../../src/history/flat-file'
import { MERGE_WINDOW_MS } from '../../../src/history/policy'
import { MockFileSystem } from '../../stubs/mock-file-system'

/**
 * The whole of `filename`'s flat-file history, snapshots carrying their
 * contents. `History.index` deliberately answers without them -- a
 * server-backed history keeps each snapshot in its own row -- so a test that
 * wants to see what was recorded reads them back through the interface.
 */
async function loadHistory(
  fs: FS,
  filename: string,
): Promise<{ snapshots: { time: string; contents: string }[]; deletedAt?: string }> {
  const history = new FlatFileHistory(fs)
  const index = await history.index(filename)
  const snapshots = await Promise.all(
    index.snapshots.map(async (s) => ({
      time: s.time,
      contents: (await history.read(filename, s.id)) ?? '<missing>',
    })),
  )
  return { ...index, snapshots }
}


/** A deferred promise handle used to control when a save "settles". */
function defer(): { promise: Promise<void>; resolve: () => void; reject: (e: unknown) => void } {
  let resolve!: () => void
  let reject!: (e: unknown) => void
  const promise = new Promise<void>((res, rej) => {
    resolve = res
    reject = rej
  })
  return { promise, resolve, reject }
}

/**
 * An in-memory fake FS whose `saveFile` can be held pending to model an open
 * writable stream. When `lockOnSave` is true it behaves like OPFS: while a save
 * is in flight (writable open) the file is locked, and `deleteFile` throws
 * `NoModificationAllowedError`. When false it behaves like Node's lock-free
 * `fs.unlink`, so the module can be proven filesystem-agnostic.
 */
class FakeFS implements FS {
  files = new Map<string, string>()
  // The pending save currently holding the writable open, if any.
  private openSave: { filename: string; deferred: ReturnType<typeof defer> } | null = null
  saveCalls: string[] = []
  deleteCalls: string[] = []
  /** Writes to internal dotted files, kept apart from the document's own. */
  internalSaves: string[] = []
  /**
   * When set, a save commits at once rather than holding its writable open
   * until `closeOpenSave()`. For tests that are not about the save race.
   */
  autoCommit = false

  constructor(private lockOnSave: boolean) {}

  /** Resolves the currently-open save, closing its writable. */
  closeOpenSave(): void {
    this.openSave?.deferred.resolve()
  }

  hasOpenSave(): boolean {
    return this.openSave !== null
  }

  getFileList(): Promise<FileEntry[]> {
    return Promise.resolve(
      [...this.files.keys()].map((name) => ({
        name,
        preview: null,
        isDirectory: false,
      })),
    )
  }

  fileExists(filename: string): Promise<boolean> {
    return Promise.resolve(this.files.has(filename))
  }

  loadFile(filename: string): Promise<string> {
    const contents = this.files.get(filename)
    if (contents === undefined) throw new Error(`No such file: ${filename}`)
    return Promise.resolve(contents)
  }

  // Bytes are part of the FS contract (#385), but nothing a file session does
  // reaches them: it saves the editor's text, and a binary file never loads
  // into the editor. Present so this is a whole FS, and loud if that changes.
  loadBytes(filename: string): Promise<Uint8Array<ArrayBuffer>> {
    return Promise.reject(
      new Error(`FakeFS: a file session should not read bytes (${filename})`),
    )
  }

  saveBytes(filename: string): Promise<void> {
    return Promise.reject(
      new Error(`FakeFS: a file session should not write bytes (${filename})`),
    )
  }

  async saveFile(filename: string, contents: string): Promise<void> {
    // The held-open writable models the *document* being edited. A history
    // file is a different file, and OPFS locks per file, so it commits at once
    // and leaves these tests about the document alone.
    if (isHiddenName(filename)) {
      this.internalSaves.push(filename)
      this.files.set(filename, contents)
      return
    }
    this.saveCalls.push(filename)
    if (this.autoCommit) {
      this.files.set(filename, contents)
      return
    }
    const deferred = defer()
    this.openSave = { filename, deferred }
    // The write only commits once the "writable" is closed (deferred resolves).
    await deferred.promise
    this.files.set(filename, contents)
    this.openSave = null
  }

  deleteFile(filename: string): Promise<void> {
    this.deleteCalls.push(filename)
    if (this.lockOnSave && this.openSave?.filename === filename) {
      const err = new Error('The file is locked.')
      err.name = 'NoModificationAllowedError'
      throw err
    }
    this.files.delete(filename)
    return Promise.resolve()
  }

  renameFile(from: string, to: string): Promise<void> {
    if (this.lockOnSave && this.openSave?.filename === from) {
      const err = new Error('The file is locked.')
      err.name = 'NoModificationAllowedError'
      throw err
    }
    const contents = this.files.get(from)
    if (contents === undefined) throw new Error(`No such file: ${from}`)
    this.files.set(to, contents)
    this.files.delete(from)
    return Promise.resolve()
  }
}

const editor = {
  getDoc: () => 'some contents',
  isEditorLoaded: () => true,
}

describe.each([
  { label: 'OPFS-like (save holds a writable lock)', lockOnSave: true },
  { label: 'Node-like (lock-free)', lockOnSave: false },
])('FileSession delete race — $label', ({ lockOnSave }) => {
  let fs: FakeFS
  let s: FileSession

  beforeEach(() => {
    fs = new FakeFS(lockOnSave)
    s = new FileSession(fs, new FlatFileHistory(fs), editor)
  })

  test('delete during an in-flight save waits for the save then removes the file', async () => {
    fs.files.set('a.scm', 'old')
    s.setCurrentFile('a.scm')

    // Kick off a save whose writable stays open (models autosave firing).
    const savePromise = s.save()
    // Let the save begin so the writable is registered as open.
    await Promise.resolve()
    expect(fs.hasOpenSave()).toBe(true)

    // Delete while the save is in flight. It must NOT reject/throw and must not
    // leave the file behind. Close the writable shortly after so the delete's
    // awaited settle() can proceed.
    const deletePromise = s.deleteFile('a.scm')
    fs.closeOpenSave()

    await expect(deletePromise).resolves.toBeUndefined()
    await savePromise

    // The file is actually gone (the bug was that it persisted).
    expect(fs.files.has('a.scm')).toBe(false)
    // Delete waited for the save, so it was never attempted on a locked file.
    expect(fs.deleteCalls).toEqual(['a.scm'])
    // The current file was cleared.
    expect(s.getCurrentFile()).toBeNull()
    // Autosave was stopped by the delete.
    expect(s.isAutosaving()).toBe(false)
  })

  test('normal delete with no in-flight save removes the file', async () => {
    fs.files.set('a.scm', 'contents')
    s.setCurrentFile('a.scm')

    await s.deleteFile('a.scm')

    expect(fs.files.has('a.scm')).toBe(false)
    expect(s.getCurrentFile()).toBeNull()
  })

  test('a save that starts after delete does not recreate the file', async () => {
    fs.files.set('a.scm', 'contents')
    s.setCurrentFile('a.scm')

    await s.deleteFile('a.scm')
    expect(s.getCurrentFile()).toBeNull()

    // Autosave fires again after the delete; with no current file it no-ops.
    await s.save()
    fs.closeOpenSave()

    expect(fs.files.has('a.scm')).toBe(false)
    expect(fs.saveCalls).toEqual([])
  })

  test('delete errors are surfaced, not swallowed', async () => {
    fs.files.set('a.scm', 'contents')
    s.setCurrentFile('a.scm')
    const boom = new Error('disk on fire')
    vi.spyOn(fs, 'deleteFile').mockRejectedValueOnce(boom)

    await expect(s.deleteFile('a.scm')).rejects.toBe(boom)
  })

  test('overwrite-delete of a non-current file serializes against a save of the current file', async () => {
    fs.files.set('current.scm', 'cur')
    fs.files.set('victim.scm', 'old')
    s.setCurrentFile('current.scm')

    const savePromise = s.save()
    await Promise.resolve()
    expect(fs.hasOpenSave()).toBe(true)

    // Deleting a different file (upload overwrite path) still awaits settle().
    const deletePromise = s.deleteFile('victim.scm')
    fs.closeOpenSave()
    await expect(deletePromise).resolves.toBeUndefined()
    await savePromise

    expect(fs.files.has('victim.scm')).toBe(false)
    // Deleting a non-current file leaves the current file intact.
    expect(s.getCurrentFile()).toBe('current.scm')
  })
})

describe('FileSession autosave lifecycle', () => {
  beforeEach(() => {
    vi.useFakeTimers()
  })
  afterEach(() => {
    vi.useRealTimers()
  })

  test('start/stop autosave toggles the timer and fires saves', () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'x')
    const s = new FileSession(fs, new FlatFileHistory(fs), editor, { autosaveIntervalMs: 1000 })
    s.setCurrentFile('a.scm')

    expect(s.isAutosaving()).toBe(false)
    s.startAutosave()
    expect(s.isAutosaving()).toBe(true)
    // Starting twice does not stack timers.
    s.startAutosave()

    vi.advanceTimersByTime(1000)
    expect(fs.saveCalls).toEqual(['a.scm'])

    s.stopAutosave()
    expect(s.isAutosaving()).toBe(false)
    vi.advanceTimersByTime(5000)
    expect(fs.saveCalls).toEqual(['a.scm'])
  })

  // Offline the timer keeps running and every tick declines (#357). Pausing
  // this way rather than stopping the timer is what makes reconnecting
  // automatic: there is nothing to restart.
  test('canSave gates autosave, and lifting it resumes saving', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'x')
    let online = false
    const s = new FileSession(fs, new FlatFileHistory(fs), editor, {
      autosaveIntervalMs: 1000,
      canSave: () => online,
    })
    s.setCurrentFile('a.scm')
    s.startAutosave()

    await vi.advanceTimersByTimeAsync(5000)
    expect(fs.saveCalls).toEqual([])
    // Still running, so nothing has to notice the reconnect and restart it.
    expect(s.isAutosaving()).toBe(true)

    online = true
    await vi.advanceTimersByTimeAsync(1000)
    expect(fs.saveCalls).toEqual(['a.scm'])
  })

  test('an explicit save is declined too, so a switch cannot half-happen', async () => {
    const fs = new FakeFS(false)
    fs.files.set('a.scm', 'on disk')
    const s = new FileSession(fs, new FlatFileHistory(fs), editor, {
      canSave: () => false,
    })
    s.setCurrentFile('a.scm')

    await s.save({ force: true })

    expect(fs.saveCalls).toEqual([])
    expect(fs.files.get('a.scm')).toBe('on disk')
  })
})

describe('FileSession switchTo (issue #238)', () => {
  test('forces a save of the outgoing file before loading the new one', async () => {
    const fs = new FakeFS(false)
    fs.files.set('a.scm', 'a on disk')
    fs.files.set('b.scm', 'b on disk')

    // The editor holds an unsaved edit to the OUTGOING file (a.scm).
    const mutableEditor = {
      getDoc: () => 'a edited',
      isEditorLoaded: () => true,
    }
    const s = new FileSession(fs, new FlatFileHistory(fs), mutableEditor)
    s.setCurrentFile('a.scm')

    // switchTo awaits the forced outgoing save, whose writable stays open until
    // we close it; do so once the save is in flight so the switch can proceed.
    const show = vi.fn()
    const switchPromise = s.switchTo('b.scm', show)
    await Promise.resolve()
    fs.closeOpenSave()
    await switchPromise

    // The outgoing file's edit was persisted before the switch (the bug lost it).
    expect(fs.files.get('a.scm')).toBe('a edited')
    // The new file's contents are handed over for the editor.
    expect(show).toHaveBeenCalledExactlyOnceWith('b on disk')
    // The session now tracks the new file.
    expect(s.getCurrentFile()).toBe('b.scm')
  })

  test('saves the outgoing file BEFORE reading the new one', async () => {
    const events: string[] = []
    const fs = new FakeFS(false)
    fs.files.set('a.scm', 'a on disk')
    fs.files.set('b.scm', 'b on disk')
    const saveSpy = vi.spyOn(fs, 'saveFile')
    saveSpy.mockImplementation((filename: string, contents: string) => {
      events.push(`save:${filename}`)
      fs.files.set(filename, contents)
      return Promise.resolve()
    })
    const loadSpy = vi.spyOn(fs, 'loadFile')
    loadSpy.mockImplementation((filename: string) => {
      events.push(`load:${filename}`)
      return Promise.resolve(fs.files.get(filename) ?? '')
    })

    const s = new FileSession(fs, new FlatFileHistory(fs), {
      getDoc: () => 'a edited',
      isEditorLoaded: () => true,
    })
    s.setCurrentFile('a.scm')

    await s.switchTo('b.scm', () => undefined)

    // The outgoing save must strictly precede the incoming load. Closing out
    // its history (issue #42) happens in between, still ahead of the load.
    expect(events).toEqual([
      'save:a.scm',
      `save:${historyFilename('a.scm')}`,
      'load:b.scm',
    ])
  })

  test('does not save when no file is currently open', async () => {
    const fs = new FakeFS(false)
    fs.files.set('b.scm', 'b on disk')
    const s = new FileSession(fs, new FlatFileHistory(fs), editor)
    // No current file (e.g. after a delete): nothing to save on switch.

    const show = vi.fn()
    await s.switchTo('b.scm', show)

    expect(fs.saveCalls).toEqual([])
    expect(show).toHaveBeenCalledExactlyOnceWith('b on disk')
    expect(s.getCurrentFile()).toBe('b.scm')
  })
})

describe('FileSession save history (issue #42)', () => {
  /** A session over a lock-free fake, editing `a.scm` with `doc()`. */
  function mkSession(doc: () => string) {
    const fs = new FakeFS(false)
    fs.autoCommit = true
    fs.files.set('a.scm', 'on disk')
    const s = new FileSession(fs, new FlatFileHistory(fs), { getDoc: doc, isEditorLoaded: () => true })
    s.setCurrentFile('a.scm')
    return { fs, s }
  }

  /** @returns the contents of every snapshot of `filename`, newest first. */
  async function snapshotsOf(fs: FakeFS, filename: string): Promise<string[]> {
    return (await loadHistory(fs, filename)).snapshots.map((sn) => sn.contents)
  }

  test('a save becomes a snapshot', async () => {
    const { fs, s } = mkSession(() => 'edited')

    await s.save()

    expect(fs.files.get('a.scm')).toBe('edited')
    expect(await snapshotsOf(fs, 'a.scm')).toEqual(['edited'])
  })

  test('a save that failed is not recorded', async () => {
    const { fs, s } = mkSession(() => 'edited')
    vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('disk on fire'))

    await s.save()

    expect(fs.files.has(historyFilename('a.scm'))).toBe(false)
  })

  test('a burst of autosaves leaves one snapshot, not one per save', async () => {
    // Autosave fires every 3s whether or not the document changed, and edits
    // inside the merge window fold into the entry already open.
    let doc = 'first'
    const { fs, s } = mkSession(() => doc)

    await s.save()
    await s.save()
    doc = 'second'
    await s.save()
    doc = 'third'
    await s.save()

    expect(fs.files.get('a.scm')).toBe('third')
    expect(await snapshotsOf(fs, 'a.scm')).toEqual(['first'])
  })

  test('an unchanged save after the first touches no storage', async () => {
    const { fs, s } = mkSession(() => 'same')
    await s.save()
    const loadFile = vi.spyOn(fs, 'loadFile')

    await s.save()

    // The cached head answered it: the history was neither read nor rewritten.
    expect(loadFile).not.toHaveBeenCalled()
    expect(fs.internalSaves).toEqual([historyFilename('a.scm')])
  })

  test('switching away closes out the outgoing file with a snapshot', async () => {
    let doc = 'first'
    const { fs, s } = mkSession(() => doc)
    fs.files.set('b.scm', 'b on disk')
    await s.save()
    // An edit that would otherwise fold into the open entry.
    doc = 'second'

    await s.switchTo('b.scm', () => undefined)

    expect(await snapshotsOf(fs, 'a.scm')).toEqual(['second', 'first'])
  })

  test('deleting keeps the history, marked, so the file can be recovered', async () => {
    const { fs, s } = mkSession(() => 'edited')
    await s.save()

    await s.deleteFile('a.scm')

    const history = await loadHistory(fs, 'a.scm')
    expect(history.deletedAt).toBeTypeOf('string')
    expect(history.snapshots.map((sn) => sn.contents)).toEqual(['edited'])
  })

  test('deleting pins the final state of a file with no history yet', async () => {
    // Deleting within a few seconds of opening, before any autosave has run.
    // Without this the file would be unrecoverable, which is half the point.
    const { fs, s } = mkSession(() => 'never saved')

    await s.deleteFile('a.scm')

    const history = await loadHistory(fs, 'a.scm')
    expect(history.snapshots.map((sn) => sn.contents)).toEqual(['never saved'])
    expect(history.deletedAt).toBeTypeOf('string')
  })

  test('replacing a file does not mark its history as of a deleted one', async () => {
    const { fs, s } = mkSession(() => 'edited')
    await s.save()

    await s.replaceFile('a.scm', () => fs.saveFile('a.scm', 'uploaded'))

    expect((await loadHistory(fs, 'a.scm')).deletedAt).toBeUndefined()
    expect(s.getCurrentFile()).toBeNull()
  })

  test('renaming carries the history to the new name', async () => {
    const { fs, s } = mkSession(() => 'edited')
    await s.save()

    await s.renameFile('a.scm', 'b.scm')

    expect(await snapshotsOf(fs, 'b.scm')).toEqual(['edited'])
    expect(fs.files.has(historyFilename('a.scm'))).toBe(false)
  })

  test('a failure to record never fails the save', async () => {
    const { fs, s } = mkSession(() => 'edited')
    vi.spyOn(fs, 'fileExists').mockRejectedValue(new Error('storage gone'))

    await expect(s.save()).resolves.toBeUndefined()
    expect(fs.files.get('a.scm')).toBe('edited')
  })
})

describe('FileSession rename', () => {
  test('rename during an in-flight save waits then renames and updates current file', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'old')
    const s = new FileSession(fs, new FlatFileHistory(fs), editor)
    s.setCurrentFile('a.scm')

    const savePromise = s.save()
    await Promise.resolve()
    expect(fs.hasOpenSave()).toBe(true)

    const renamePromise = s.renameFile('a.scm', 'b.scm')
    fs.closeOpenSave()
    await expect(renamePromise).resolves.toBeUndefined()
    await savePromise

    expect(fs.files.has('a.scm')).toBe(false)
    expect(fs.files.has('b.scm')).toBe(true)
    expect(s.getCurrentFile()).toBe('b.scm')
    expect(s.isAutosaving()).toBe(false)
  })

  test('renaming some other file leaves the open one open', async () => {
    // The current file used to follow every rename, whichever file was
    // renamed -- so renaming another file silently pointed the session (and
    // therefore the next autosave) at a name the editor was not holding.
    const fs = new FakeFS(true)
    fs.files.set('open.scm', 'open')
    fs.files.set('other.scm', 'other')
    const s = new FileSession(fs, new FlatFileHistory(fs), editor)
    s.setCurrentFile('open.scm')

    await s.renameFile('other.scm', 'renamed.scm')

    expect(fs.files.has('renamed.scm')).toBe(true)
    expect(s.getCurrentFile()).toBe('open.scm')
  })
})

describe('FileSession and changes from somewhere else (issue #884)', () => {
  /** A session with `a.scm` open, which holds `one`, on a file system of its own. */
  async function open(options: FileSessionOptions = {}) {
    const fs = await MockFileSystem.create()
    await fs.saveFile('a.scm', 'one')
    const editor = { text: '', show: (contents: string) => { editor.text = contents } }
    const s = new FileSession(
      fs,
      new FlatFileHistory(fs),
      { getDoc: () => editor.text, isEditorLoaded: () => true },
      options,
    )
    await s.switchTo('a.scm', editor.show)
    return { fs, s, editor }
  }

  test('a file that has not changed is not written', async () => {
    const { fs, s, editor } = await open()
    const saveFile = vi.spyOn(fs, 'saveFile')

    await s.save()
    editor.text = 'two'
    await s.save()
    await s.save()
    editor.text = 'one'
    await s.save()

    const writes = saveFile.mock.calls.filter(([filename]) => filename === 'a.scm')
    expect(writes).toEqual([['a.scm', 'two', 'one'], ['a.scm', 'one', 'two']])
  })

  // The history skips edits within a minute of each other, so leaving has to
  // record them even though they are in the file already.
  test('leaving a file that is saved still closes out its history', async () => {
    const { fs, s, editor } = await open()
    await s.save()
    editor.text = 'two'
    await s.save()

    await s.leaveCurrentFile()

    const { snapshots } = await loadHistory(fs, 'a.scm')
    expect(snapshots.map((snapshot) => snapshot.contents)).toEqual(['two', 'one'])
  })

  // Loading takes a while on a slow connection, and the editor still takes edits.
  test('what is typed while another file loads is saved', async () => {
    const { fs, s, editor } = await open()
    await fs.saveFile('b.scm', 'other')
    const load = fs.loadFile.bind(fs)
    vi.spyOn(fs, 'loadFile').mockImplementationOnce((filename) => {
      editor.text = 'typed meanwhile'
      return load(filename)
    })

    await s.switchTo('b.scm', editor.show)
    expect(editor.text).toBe('other')
    expect(s.getCurrentFile()).toBe('b.scm')
    expect(await fs.loadFile('a.scm')).toBe('typed meanwhile')
  })

  // Autosave goes on in the meantime.
  test.each(['a.scm', 'b.scm'])(
    'what is typed and saved while %s loads is not left behind', async (filename) => {
      const { fs, s, editor } = await open()
      await fs.saveFile('b.scm', 'other')
      const load = fs.loadFile.bind(fs)
      vi.spyOn(fs, 'loadFile').mockImplementationOnce(async (name) => {
        const contents = await load(name)
        editor.text = 'typed meanwhile'
        await s.save()
        return contents
      })

      await s.switchTo(filename, editor.show)
      expect(editor.text).toBe(filename === 'a.scm' ? 'typed meanwhile' : 'other')
      const { snapshots } = await loadHistory(fs, 'a.scm')
      expect(snapshots[0].contents).toBe('typed meanwhile')
    })

  test('a file that cannot be saved is not left', async () => {
    const { fs, s, editor } = await open()
    vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('no'))
    editor.text = 'two'
    await expect(s.leaveCurrentFile()).rejects.toThrow(UnsavedEditsError)
    expect(s.getCurrentFile()).toBe('a.scm')

    await s.leaveCurrentFile()
    expect(s.getCurrentFile()).toBeNull()
    expect(await fs.loadFile('a.scm')).toBe('two')
  })

  // The file's own line breaks are not an edit, and the editor never has them.
  test('a file from Windows that nobody edits counts as saved', async () => {
    let online = true
    const { fs, s, editor } = await open({ canSave: () => online })
    await fs.saveFile('b.txt', 'one\r\ntwo\r\n')
    await s.switchTo('b.txt', () => { editor.text = 'one\ntwo\n' })
    await s.save()
    expect(await fs.loadFile('b.txt')).toBe('one\r\ntwo\r\n')

    online = false
    expect(s.hasStrandedEdits()).toBe(false)
    await s.leaveCurrentFile()
    expect(s.getCurrentFile()).toBeNull()
  })

  // Two files from Windows that were joined have a byte order mark in the middle.
  test('deleting all that is before a byte order mark can be saved', async () => {
    const { s, editor } = await open()
    editor.text = '; notes\n\uFEFF(define x 1)'
    await s.save()
    editor.text = '\uFEFF(define x 1)'
    await s.leaveCurrentFile()
    expect(s.getCurrentFile()).toBeNull()
  })

  /** Makes the next call of `method` wait, and returns what lets it go on. */
  function hold(fs: MockFileSystem, method: 'renameFile' | 'deleteFile') {
    const run = fs[method].bind(fs) as (...args: string[]) => Promise<void>
    let go: (error?: Error) => void = () => undefined
    const gate = new Promise<void>((resolve, reject) => {
      go = (error) => { if (error) reject(error); else resolve() }
    })
    vi.spyOn(fs, method).mockImplementationOnce(async (...args: string[]) => {
      await gate
      await run(...args)
    })
    return (error?: Error) => { go(error) }
  }

  // The session used to say that no file was open in the meantime, and to name
  // the renamed one afterwards, whatever had been opened by then.
  test.each([
    ['works', undefined, 'b.scm'],
    ['fails', new Error('no'), 'a.scm'],
  ])('a file opened while a rename runs that %s stays apart', async (_, error, name) => {
    const { fs, s, editor } = await open()
    await fs.saveFile('other.scm', 'other')
    const go = hold(fs, 'renameFile')
    const renaming = s.renameFile('a.scm', 'b.scm').catch(() => undefined)
    await Promise.resolve()
    editor.text = 'typed meanwhile'
    const switching = s.switchTo('other.scm', editor.show)
    go(error)
    await Promise.all([renaming, switching])
    await s.save()

    expect(s.getCurrentFile()).toBe('other.scm')
    expect(await fs.loadFile('other.scm')).toBe('other')
    expect(await fs.loadFile(name)).toBe('typed meanwhile')
  })

  test('a file opened while a delete runs that fails stays apart', async () => {
    const { fs, s, editor } = await open()
    await fs.saveFile('other.scm', 'other')
    const go = hold(fs, 'deleteFile')
    const deleting = s.deleteFile('a.scm').catch(() => undefined)
    const switching = s.switchTo('other.scm', editor.show)
    go(new Error('no'))
    await Promise.all([deleting, switching])
    await s.save()

    expect(s.getCurrentFile()).toBe('other.scm')
    expect(await fs.loadFile('a.scm')).toBe('one')
  })

  // The editor's text goes to a copy, so it is not in the file that is renamed.
  test('renaming a file that was changed elsewhere too renames that version', async () => {
    const { fs, s, editor } = await open()
    await fs.saveFile('a.scm', 'theirs')
    editor.text = 'mine'
    await s.renameFile('a.scm', 'b.scm')

    expect(await fs.loadFile('b.scm')).toBe('theirs')
    expect(s.getCurrentFile()).toBe('a (from this browser).scm')
    expect(await fs.loadFile('a (from this browser).scm')).toBe('mine')
  })

  test('the session goes on with the copy, history included', async () => {
    const kept: string[][] = []
    const { fs, s, editor } = await open({
      onKeptBoth: (...names) => kept.push(names),
    })
    await fs.saveFile('a.scm', 'theirs')

    editor.text = 'mine'
    await s.save()
    editor.text = 'mine, and more'
    await s.save()

    const copy = 'a (from this browser).scm'
    expect(s.getCurrentFile()).toBe(copy)
    expect(kept).toEqual([['a.scm', copy]])
    expect(await fs.loadFile('a.scm')).toBe('theirs')
    expect(await fs.loadFile(copy)).toBe('mine, and more')
    expect((await loadHistory(fs, copy)).snapshots.map((sn) => sn.contents)).toEqual(['mine'])
  })

  // The request can arrive although the reply never does, and then the file
  // holds something new that is nevertheless ours.
  test('a save that lost its reply does not pass for a change', async () => {
    const onKeptBoth = vi.fn()
    const { fs, s, editor } = await open({ onKeptBoth })
    const save = fs.saveFile.bind(fs)
    vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
      await save(...args)
      throw new Error('connection lost')
    })

    editor.text = 'two'
    await s.save()
    editor.text = 'three'
    await s.save()

    expect(await fs.loadFile('a.scm')).toBe('three')
    expect(onKeptBoth).not.toHaveBeenCalled()
  })

  // Undoing brings back the text from before the lost save, but the file may
  // have the text from after it.
  test('undoing after a save that lost its reply is saved too', async () => {
    const { fs, s, editor } = await open()
    const save = fs.saveFile.bind(fs)
    vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
      await save(...args)
      throw new Error('connection lost')
    })
    editor.text = 'one, oops'
    await s.save()

    editor.text = 'one'
    expect(await s.takeNewer()).toBeNull()
    await s.save()

    expect(await fs.loadFile('a.scm')).toBe('one')
    expect(s.getCurrentFile()).toBe('a.scm')
  })

  test('only edits that cannot be saved are stranded', async () => {
    let online = true
    const { s, editor } = await open({ canSave: () => online })
    editor.text = 'two'
    expect(s.hasStrandedEdits()).toBe(false)

    online = false
    expect(s.hasStrandedEdits()).toBe(true)
    editor.text = 'one'
    expect(s.hasStrandedEdits()).toBe(false)
  })

  describe('the history of a file nobody is typing in', () => {
    beforeEach(() => { vi.useFakeTimers() })
    afterEach(() => { vi.useRealTimers() })

    /** A session whose last edit was too soon after the one before to record. */
    async function openAfterTwoEdits() {
      const opened = await open()
      opened.editor.text = 'two'
      await opened.s.save()
      opened.editor.text = 'three'
      await opened.s.save()
      return opened
    }

    const recorded = async (fs: FS) =>
      (await loadHistory(fs, 'a.scm')).snapshots.map((sn) => sn.contents)

    test('gets the last edits a little later', async () => {
      const { fs, s } = await openAfterTwoEdits()
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await s.save()
      expect(await recorded(fs)).toEqual(['three', 'one'])
    })

    // Edits kept in a browser count as saved if they are in the history (#363),
    // but the page that saved these may have closed before it could record them.
    test.each([
      ['opened', (s: FileSession) => s.switchTo('a.scm', () => undefined)],
      ['brought up to date', (s: FileSession) => s.takeNewer()],
    ])('gets a version from elsewhere that is %s and then replaced', async (_, load) => {
      const { fs, s, editor } = await openAfterTwoEdits()
      await fs.saveFile('a.scm', 'theirs')
      await load(s)
      editor.text = 'mine'
      await s.save()
      expect((await recorded(fs))[0]).toBe('theirs')
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await s.save()
      expect((await recorded(fs)).slice(0, 2)).toEqual(['mine', 'theirs'])
    })

    // As the editor has them, without the line breaks that Windows puts there.
    test('gets an uploaded file from Windows that nobody edits', async () => {
      const { fs, s, editor } = await openAfterTwoEdits()
      await s.replaceFile('a.scm', () => fs.saveFile('a.scm', 'x\r\ny'))
      await s.switchTo('a.scm', () => { editor.text = 'x\ny' })
      await s.save()
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await s.save()
      expect((await recorded(fs))[0]).toBe('x\ny')
    })

    test('does not get them on top of newer work from elsewhere', async () => {
      const { fs, s } = await openAfterTwoEdits()
      await fs.saveFile('a.scm', 'theirs')
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await s.save()
      expect(await recorded(fs)).toEqual(['one'])
    })
  })

  test('a renamed file is still checked', async () => {
    const { fs, s, editor } = await open()
    await s.renameFile('a.scm', 'b.scm')
    await fs.saveFile('b.scm', 'theirs')

    editor.text = 'mine'
    await s.save()

    expect(await fs.loadFile('b.scm')).toBe('theirs')
  })

  test('edits made during a save are not lost by switching files', async () => {
    const { fs, s, editor } = await open()
    await fs.saveFile('b.scm', 'other')

    editor.text = 'two'
    const saving = s.save()
    editor.text = 'three'
    await s.switchTo('b.scm', () => undefined)
    await saving

    expect(await fs.loadFile('a.scm')).toBe('three')
  })

  test('takes a newer version if everything here is saved', async () => {
    const { fs, s, editor } = await open()
    expect(await s.takeNewer()).toBeNull()

    await fs.saveFile('a.scm', 'theirs')
    expect(await s.takeNewer()).toBe('theirs')

    // It is what the next save replaces.
    editor.text = 'theirs, and mine'
    await s.save()
    expect(await fs.loadFile('a.scm')).toBe('theirs, and mine')
  })

  test('takes nothing over unsaved edits, even ones made while it looks', async () => {
    const { fs, s, editor } = await open()
    await fs.saveFile('a.scm', 'theirs')

    const looking = s.takeNewer()
    editor.text = 'mine'
    expect(await looking).toBeNull()
    expect(await s.takeNewer()).toBeNull()
  })

  test('takes nothing while there is no connection', async () => {
    const { fs, s } = await open({ canSave: () => false })
    await fs.saveFile('a.scm', 'theirs')
    expect(await s.takeNewer()).toBeNull()
  })
})
