import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { isHiddenName, type FileEntry, type FS } from '../../../src/fs/fs'
import { FileSession, UnsavedEditsError } from '../../../src/app/web/file-session'
import type { SavingOptions } from '../../../src/app/web/whole-file-document'
import {
  FlatFileHistory,
  historyFilename,
} from '../../../src/history/flat-file'
import { MERGE_WINDOW_MS } from '../../../src/history/policy'
import { localBackend } from '../../../src/fs'
import { editTo } from '../../../src/live/text'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { required } from '../../dom'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { UnsavedEdits } from '../../../src/app/web/unsaved-edits'
import { flushPromises } from '@vue/test-utils'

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

  failOpenSave(): void {
    this.openSave?.deferred.reject(new Error('no'))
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

/** A session on `fs`, with what someone at its editor and its autosave can do. */
function sessionOn(fs: FS, options: SavingOptions = {}) {
  const s = new FileSession(localBackend(fs), options)
  const file = () => required(s.getOpenFile(), 'an open file')
  const editor = {
    get text() { return file().text.toString() },
    set text(contents: string) { editTo(file().text, contents) },
  }
  return {
    s,
    editor,
    open: (filename: string) => s.switchTo(filename, () => undefined),
    /** Saves as autosave does. With no file open, there is none. */
    save: async () => { await s.getOpenFile()?.settled() },
  }
}

describe.each([
  { label: 'OPFS-like (save holds a writable lock)', lockOnSave: true },
  { label: 'Node-like (lock-free)', lockOnSave: false },
])('FileSession delete race — $label', ({ lockOnSave }) => {
  let fs: FakeFS
  let s: FileSession
  let save: () => Promise<void>

  /** Opens `filename`, and types in it. */
  let openAndEdit: (filename: string) => Promise<void>

  beforeEach(() => {
    fs = new FakeFS(lockOnSave)
    const session = sessionOn(fs)
    ;({ s, save } = session)
    openAndEdit = async (filename) => {
      await session.open(filename)
      session.editor.text = 'some contents'
    }
  })

  afterEach(() => { s.discardOpenFile() })

  test('delete during an in-flight save waits for the save then removes the file', async () => {
    fs.files.set('a.scm', 'old')
    await openAndEdit('a.scm')

    // Kick off a save whose writable stays open (models autosave firing).
    const savePromise = save()
    // Let the save begin so the writable is registered as open.
    await Promise.resolve()
    expect(fs.hasOpenSave()).toBe(true)

    // Delete while the save is in flight. It must NOT reject/throw and must not
    // leave the file behind. Close the writable only once the delete has got as
    // far as it does by itself.
    const deletePromise = s.deleteFile('a.scm')
    await flushPromises()
    expect(fs.deleteCalls).toEqual([])
    fs.closeOpenSave()

    await expect(deletePromise).resolves.toBeUndefined()
    await savePromise

    // The file is actually gone (the bug was that it persisted).
    expect(fs.files.has('a.scm')).toBe(false)
    // Delete waited for the save, so it was never attempted on a locked file.
    expect(fs.deleteCalls).toEqual(['a.scm'])
    // The current file was cleared.
    expect(s.getCurrentFile()).toBeNull()
  })

  test('a file is replaced only after a save of it that is in flight', async () => {
    fs.files.set('a.scm', 'old')
    await openAndEdit('a.scm')
    const saving = save()
    const replacing = s.replaceFile('a.scm', () => {
      fs.files.set('a.scm', 'uploaded')
      return Promise.resolve()
    })
    await flushPromises()
    fs.closeOpenSave()
    await Promise.all([saving, replacing])

    expect(fs.files.get('a.scm')).toBe('uploaded')
  })

  test('normal delete with no in-flight save removes the file', async () => {
    fs.files.set('a.scm', 'contents')
    await openAndEdit('a.scm')

    await s.deleteFile('a.scm')

    expect(fs.files.has('a.scm')).toBe(false)
    expect(s.getCurrentFile()).toBeNull()
  })

  test('a save that starts after delete does not recreate the file', async () => {
    fs.files.set('a.scm', 'contents')
    await openAndEdit('a.scm')

    const file = s.getOpenFile()

    await s.deleteFile('a.scm')
    expect(s.getCurrentFile()).toBeNull()

    await file?.settled()
    fs.closeOpenSave()

    expect(fs.files.has('a.scm')).toBe(false)
    expect(fs.saveCalls).toEqual([])
  })

  test('delete errors are surfaced, not swallowed', async () => {
    fs.files.set('a.scm', 'contents')
    await openAndEdit('a.scm')
    const boom = new Error('disk on fire')
    vi.spyOn(fs, 'deleteFile').mockRejectedValueOnce(boom)

    await expect(s.deleteFile('a.scm')).rejects.toBe(boom)
  })

  test('overwrite-delete of a non-current file serializes against a save of the current file', async () => {
    fs.files.set('current.scm', 'cur')
    fs.files.set('victim.scm', 'old')
    await openAndEdit('current.scm')

    const savePromise = save()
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

  test('autosave runs for as long as a file is open', async () => {
    const fs = new FakeFS(true)
    fs.autoCommit = true
    fs.files.set('a.scm', 'x')
    fs.files.set('b.scm', 'y')
    const { s, editor, open } = sessionOn(fs, { autosaveIntervalMs: 1000 })
    await open('a.scm')

    editor.text = 'one'
    await vi.advanceTimersByTimeAsync(1000)
    expect(fs.saveCalls).toEqual(['a.scm'])
    await vi.advanceTimersByTimeAsync(5000)
    expect(fs.saveCalls).toEqual(['a.scm'])

    // Of the file that is open now, once.
    await open('b.scm')
    expect(vi.getTimerCount()).toBe(1)
    editor.text = 'two'
    await vi.advanceTimersByTimeAsync(1000)
    expect(fs.saveCalls).toEqual(['a.scm', 'b.scm'])

    await s.switchToBinary('p.png')
    expect(vi.getTimerCount()).toBe(0)

    await open('b.scm')
    s.discardOpenFile()
    expect(vi.getTimerCount()).toBe(0)
  })

  // The page can close while a slow save is still at it.
  test('what is typed during a save is kept in the browser at the next tick', async () => {
    installMemoryStorage()
    try {
      const fs = new FakeFS(true)
      fs.files.set('a.scm', 'x')
      const { editor, open } = sessionOn(fs, {
        autosaveIntervalMs: 1000,
        unsavedEdits: new UnsavedEdits('u1', '1'),
      })
      await open('a.scm')
      editor.text = 'one'
      await vi.advanceTimersByTimeAsync(1000)
      expect(fs.hasOpenSave()).toBe(true)

      editor.text = 'two'
      await vi.advanceTimersByTimeAsync(1000)
      const kept = new UnsavedEdits('u1', '2').earlier()
      expect(kept.map(({ contents }) => contents)).toEqual(['two'])
    } finally {
      uninstallMemoryStorage()
    }
  })

  test('what is typed and undone while a picture opens is not kept', async () => {
    installMemoryStorage()
    try {
      const fs = new FakeFS(true)
      fs.files.set('a.scm', 'x')
      const { s, editor, open } = sessionOn(fs, {
        autosaveIntervalMs: 1000,
        unsavedEdits: new UnsavedEdits('u1', '1'),
      })
      await open('a.scm')
      // A slow history, for the ticks below.
      const save = defer()
      vi.spyOn(fs, 'fileExists').mockImplementationOnce(() => save.promise.then(() => false))
      const switching = s.switchToBinary('p.png')
      await vi.advanceTimersByTimeAsync(0)
      editor.text = 'oops'
      await vi.advanceTimersByTimeAsync(1000)
      expect(new UnsavedEdits('u1', '2').earlier()).toHaveLength(1)
      editor.text = 'x'
      save.resolve()
      await switching
      expect(new UnsavedEdits('u1', '2').earlier()).toEqual([])
    } finally {
      uninstallMemoryStorage()
    }
  })

  test('a file that is discarded during a save says nothing more', async () => {
    installMemoryStorage()
    try {
      const fs = new FakeFS(true)
      fs.files.set('a.scm', 'x')
      const said = vi.fn()
      const { s, editor, open, save } = sessionOn(fs, {
        onSaved: said,
        onSaveError: said,
        unsavedEdits: new UnsavedEdits('u1', '1'),
      })
      for (const end of ['saved', 'failed']) {
        await open('a.scm')
        editor.text = end
        const saving = save()
        editor.text = 'typed meanwhile'
        s.discardOpenFile()
        if (end === 'saved') fs.closeOpenSave()
        else fs.failOpenSave()
        await saving
        expect(said).not.toHaveBeenCalled()
        expect(new UnsavedEdits('u1', '2').earlier()).toEqual([])
      }
    } finally {
      uninstallMemoryStorage()
    }
  })

  // The save would otherwise land after the file was read again.
  test('a file is opened again only after its last save', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'x')
    const { s, editor, open, save } = sessionOn(fs)
    await open('a.scm')
    editor.text = 'two'
    const saving = save()
    s.discardOpenFile()
    const opening = open('a.scm')
    await flushPromises()
    fs.closeOpenSave()
    await Promise.all([saving, opening])
    expect(editor.text).toBe('two')
    s.discardOpenFile()
  })

  // A page that is closing may get no further than this.
  test('a save sends its request at once', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'x')
    const { s, editor, open, save } = sessionOn(fs)
    await open('a.scm')
    editor.text = 'one'
    void save()
    expect(fs.saveCalls).toEqual(['a.scm'])
    s.discardOpenFile()
  })

  // Offline the timer keeps running and every tick declines (#357). Pausing
  // this way rather than stopping the timer is what makes reconnecting
  // automatic: there is nothing to restart.
  test('canSave gates autosave, and lifting it resumes saving', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'x')
    let online = false
    const { editor, open } = sessionOn(fs, {
      autosaveIntervalMs: 1000,
      canSave: () => online,
    })
    await open('a.scm')
    editor.text = 'some contents'

    await vi.advanceTimersByTimeAsync(5000)
    expect(fs.saveCalls).toEqual([])

    // Nothing has to notice the reconnect and restart it.
    online = true
    await vi.advanceTimersByTimeAsync(1000)
    expect(fs.saveCalls).toEqual(['a.scm'])
  })

  test('an explicit save is declined too, so a switch cannot half-happen', async () => {
    const fs = new FakeFS(false)
    fs.files.set('a.scm', 'on disk')
    const { s, editor, open } = sessionOn(fs, { canSave: () => false })
    await open('a.scm')
    editor.text = 'some contents'

    expect(await s.getOpenFile()?.pin()).toBe(false)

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
    const { s, editor, open } = sessionOn(fs)
    await open('a.scm')
    editor.text = 'a edited'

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
    expect(show).toHaveBeenCalledExactlyOnceWith(s.getOpenFile())
    expect(editor.text).toBe('b on disk')
    // The session now tracks the new file.
    expect(s.getCurrentFile()).toBe('b.scm')
  })

  test('saves the outgoing file BEFORE reading the new one', async () => {
    const events: string[] = []
    const fs = new FakeFS(false)
    fs.files.set('a.scm', 'a on disk')
    fs.files.set('b.scm', 'b on disk')
    const { editor, open } = sessionOn(fs)
    await open('a.scm')
    editor.text = 'a edited'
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

    await open('b.scm')

    // The outgoing save must strictly precede the incoming load. Closing out
    // its history (issue #42) happens in between, still ahead of the load.
    expect(events.slice(0, 2)).toEqual([
      'save:a.scm',
      `save:${historyFilename('a.scm')}`,
    ])
    expect(events.indexOf('load:b.scm')).toBe(events.length - 1)
  })

  test('does not save when no file is currently open', async () => {
    const fs = new FakeFS(false)
    fs.files.set('b.scm', 'b on disk')
    const { s, editor } = sessionOn(fs)
    // No current file (e.g. after a delete): nothing to save on switch.

    const show = vi.fn()
    await s.switchTo('b.scm', show)

    expect(fs.saveCalls).toEqual([])
    expect(show).toHaveBeenCalledExactlyOnceWith(s.getOpenFile())
    expect(editor.text).toBe('b on disk')
    expect(s.getCurrentFile()).toBe('b.scm')
  })
})

describe('FileSession save history (issue #42)', () => {
  /** A session over a lock-free fake, with `a.scm` open, which holds `contents`. */
  async function mkSession(contents: string) {
    const fs = new FakeFS(false)
    fs.autoCommit = true
    fs.files.set('a.scm', contents)
    const session = sessionOn(fs)
    await session.open('a.scm')
    return { fs, ...session }
  }

  /** @returns the contents of every snapshot of `filename`, newest first. */
  async function snapshotsOf(fs: FakeFS, filename: string): Promise<string[]> {
    return (await loadHistory(fs, filename)).snapshots.map((sn) => sn.contents)
  }

  test('a save becomes a snapshot', async () => {
    const { fs, s, editor } = await mkSession('on disk')

    editor.text = 'edited'
    await s.getOpenFile()?.pin()

    expect(fs.files.get('a.scm')).toBe('edited')
    expect(await snapshotsOf(fs, 'a.scm')).toEqual(['edited', 'on disk'])
  })

  // As a program can do (#902), for as long as it runs.
  test('a file that changes during each save ends up in a few versions', async () => {
    const { fs, s, editor } = await mkSession('on disk')
    const saveFile = fs.saveFile.bind(fs)
    let writes = 0
    vi.spyOn(fs, 'saveFile').mockImplementation((...args) => {
      if (args[0] === 'a.scm') editor.text = `write ${++writes}`
      return saveFile(...args)
    })
    editor.text = 'edited'

    expect(await s.getOpenFile()?.pin()).toBe(false)
    expect((await snapshotsOf(fs, 'a.scm')).length).toBeLessThan(10)
  })

  test('a save that failed is not recorded', async () => {
    const { fs, editor, save } = await mkSession('on disk')
    editor.text = 'edited'
    vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('disk on fire'))

    await save()

    expect(fs.files.has(historyFilename('a.scm'))).toBe(false)
  })

  test('a burst of autosaves leaves one snapshot, not one per save', async () => {
    // Autosave fires every 3s whether or not the document changed, and edits
    // inside the merge window fold into the entry already open.
    const { fs, editor, save } = await mkSession('first')

    await save()
    await save()
    editor.text = 'second'
    await save()
    editor.text = 'third'
    await save()

    expect(fs.files.get('a.scm')).toBe('third')
    expect(await snapshotsOf(fs, 'a.scm')).toEqual(['first'])
  })

  test('an unchanged save after the first touches no storage', async () => {
    const { fs, save } = await mkSession('same')
    await save()
    const loadFile = vi.spyOn(fs, 'loadFile')

    await save()

    // The cached head answered it: the history was neither read nor rewritten.
    expect(loadFile).not.toHaveBeenCalled()
    expect(fs.internalSaves).toEqual([historyFilename('a.scm')])
  })

  test('switching away closes out the outgoing file with a snapshot', async () => {
    const { fs, editor, open, save } = await mkSession('first')
    fs.files.set('b.scm', 'b on disk')
    await save()
    // An edit that would otherwise fold into the open entry.
    editor.text = 'second'

    await open('b.scm')

    expect(await snapshotsOf(fs, 'a.scm')).toEqual(['second', 'first'])
  })

  test('deleting keeps the history, marked, so the file can be recovered', async () => {
    const { fs, s, save } = await mkSession('edited')
    await save()

    await s.deleteFile('a.scm')

    const history = await loadHistory(fs, 'a.scm')
    expect(history.deletedAt).toBeTypeOf('string')
    expect(history.snapshots.map((sn) => sn.contents)).toEqual(['edited'])
  })

  test('deleting pins the final state of a file with no history yet', async () => {
    // Deleting within a few seconds of opening, before any autosave has run.
    // Without this the file would be unrecoverable, which is half the point.
    const { fs, s, editor } = await mkSession('on disk')
    editor.text = 'never saved'

    await s.deleteFile('a.scm')

    const history = await loadHistory(fs, 'a.scm')
    expect(history.snapshots.map((sn) => sn.contents)).toEqual(['never saved'])
    expect(history.deletedAt).toBeTypeOf('string')
  })

  test('replacing a file does not mark its history as of a deleted one', async () => {
    const { fs, s, save } = await mkSession('edited')
    await save()

    await s.replaceFile('a.scm', () => fs.saveFile('a.scm', 'uploaded'))

    expect((await loadHistory(fs, 'a.scm')).deletedAt).toBeUndefined()
    expect(s.getCurrentFile()).toBeNull()
  })

  test('renaming carries the history to the new name', async () => {
    const { fs, s, save } = await mkSession('edited')
    await save()

    await s.renameFile('a.scm', 'b.scm')

    expect(await snapshotsOf(fs, 'b.scm')).toEqual(['edited'])
    expect(fs.files.has(historyFilename('a.scm'))).toBe(false)
  })

  test('a failure to record never fails the save', async () => {
    const { fs, editor, save } = await mkSession('on disk')
    editor.text = 'edited'
    vi.spyOn(fs, 'fileExists').mockRejectedValue(new Error('storage gone'))

    await expect(save()).resolves.toBeUndefined()
    expect(fs.files.get('a.scm')).toBe('edited')
  })
})

describe('FileSession rename', () => {
  test('rename during an in-flight save waits then renames and updates current file', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'old')
    const { s, editor, open, save } = sessionOn(fs)
    await open('a.scm')
    editor.text = 'some contents'

    const savePromise = save()
    await Promise.resolve()
    expect(fs.hasOpenSave()).toBe(true)

    const renamePromise = s.renameFile('a.scm', 'b.scm')
    fs.closeOpenSave()
    await expect(renamePromise).resolves.toBeUndefined()
    await savePromise

    expect(fs.files.has('a.scm')).toBe(false)
    expect(fs.files.has('b.scm')).toBe(true)
    expect(s.getCurrentFile()).toBe('b.scm')
  })

  test('what is saved during a rename goes to the new name', async () => {
    const fs = new FakeFS(false)
    fs.autoCommit = true
    fs.files.set('a.scm', 'old')
    const { s, editor, open, save } = sessionOn(fs)
    await open('a.scm')
    const rename = fs.renameFile.bind(fs)
    let saving = Promise.resolve()
    vi.spyOn(fs, 'renameFile').mockImplementationOnce(async (from, to) => {
      editor.text = 'typed meanwhile'
      saving = save()
      await flushPromises()
      await rename(from, to)
    })
    await s.renameFile('a.scm', 'b.scm')
    await saving
    expect([...fs.files.keys()].filter((name) => !isHiddenName(name))).toEqual(['b.scm'])
    expect(fs.files.get('b.scm')).toBe('typed meanwhile')
    s.discardOpenFile()
  })

  test('a picture that is open is followed to its new name', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.png', '')
    const { s } = sessionOn(fs)
    await s.switchToBinary('a.png')
    await s.renameFile('a.png', 'b.png')
    expect(s.getCurrentFile()).toBe('b.png')
  })

  // It used to open, and its first save then made it again.
  test('a file that is being renamed cannot be opened by its old name', async () => {
    const fs = new FakeFS(true)
    fs.files.set('a.scm', 'x')
    const { s, open } = sessionOn(fs)
    const rename = fs.renameFile.bind(fs)
    const answer = defer()
    vi.spyOn(fs, 'renameFile').mockImplementationOnce(async (from, to) => {
      await answer.promise
      await rename(from, to)
    })
    const renaming = s.renameFile('a.scm', 'b.scm')
    const opening = open('a.scm')
    await flushPromises()
    answer.resolve()
    await expect(opening).rejects.toThrow('No such file')
    await renaming
  })

  test('renaming some other file leaves the open one open', async () => {
    // The current file used to follow every rename, whichever file was
    // renamed -- so renaming another file silently pointed the session (and
    // therefore the next autosave) at a name the editor was not holding.
    const fs = new FakeFS(true)
    fs.files.set('open.scm', 'open')
    fs.files.set('other.scm', 'other')
    const { s, open } = sessionOn(fs)
    await open('open.scm')

    await s.renameFile('other.scm', 'renamed.scm')

    expect(fs.files.has('renamed.scm')).toBe(true)
    expect(s.getCurrentFile()).toBe('open.scm')
  })
})

describe('FileSession and changes from somewhere else (issue #884)', () => {
  /** A session with `a.scm` open, which holds `one`, on a file system of its own. */
  async function open(options: SavingOptions = {}) {
    const fs = await MockFileSystem.create()
    await fs.saveFile('a.scm', 'one')
    const { s, editor, open, save } = sessionOn(fs, options)
    await open('a.scm')
    return { fs, s, editor, open, save }
  }

  test('a file that has not changed is not written', async () => {
    const { fs, editor, save } = await open()
    const saveFile = vi.spyOn(fs, 'saveFile')

    await save()
    editor.text = 'two'
    await save()
    await save()
    editor.text = 'one'
    await save()

    const writes = saveFile.mock.calls.filter(([filename]) => filename === 'a.scm')
    expect(writes).toEqual([['a.scm', 'two', 'one'], ['a.scm', 'one', 'two']])
  })

  // The history skips edits within a minute of each other, so leaving has to
  // record them even though they are in the file already.
  test('leaving a file that is saved still closes out its history', async () => {
    const { fs, s, editor, save } = await open()
    await save()
    editor.text = 'two'
    await save()

    await s.switchToBinary('p.png')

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

    await s.switchTo('b.scm', () => undefined)
    expect(editor.text).toBe('other')
    expect(s.getCurrentFile()).toBe('b.scm')
    expect(await fs.loadFile('a.scm')).toBe('typed meanwhile')
  })

  // Autosave goes on in the meantime.
  test.each(['a.scm', 'b.scm'])(
    'what is typed and saved while %s loads is not left behind', async (filename) => {
      const { fs, s, editor, save } = await open()
      await fs.saveFile('b.scm', 'other')
      const load = fs.loadFile.bind(fs)
      vi.spyOn(fs, 'loadFile').mockImplementationOnce(async (name) => {
        const contents = await load(name)
        editor.text = 'typed meanwhile'
        await save()
        return contents
      })

      await s.switchTo(filename, () => undefined)
      expect(editor.text).toBe(filename === 'a.scm' ? 'typed meanwhile' : 'other')
      const { snapshots } = await loadHistory(fs, 'a.scm')
      expect(snapshots[0].contents).toBe('typed meanwhile')
    })

  // Then the text is what it was before, but the file is not.
  test('what is typed, saved and undone while another file loads is saved', async () => {
    const { fs, s, editor, save } = await open()
    await fs.saveFile('b.scm', 'other')
    const load = fs.loadFile.bind(fs)
    vi.spyOn(fs, 'loadFile').mockImplementationOnce(async (name) => {
      editor.text = 'one, oops'
      await save()
      editor.text = 'one'
      return load(name)
    })

    await s.switchTo('b.scm', () => undefined)
    expect(s.getCurrentFile()).toBe('b.scm')
    expect(await fs.loadFile('a.scm')).toBe('one')
  })

  test('a file that cannot be saved is not left', async () => {
    const { fs, s, editor } = await open()
    vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('no'))
    editor.text = 'two'
    await expect(s.switchToBinary('p.png')).rejects.toThrow(UnsavedEditsError)
    expect(s.getCurrentFile()).toBe('a.scm')

    await s.switchToBinary('p.png')
    expect(s.getCurrentFile()).toBe('p.png')
    expect(s.getOpenFile()).toBeNull()
    expect(await fs.loadFile('a.scm')).toBe('two')
  })

  // The file's own line breaks are not an edit, and the editor never has them.
  test('a file from Windows that nobody edits counts as saved', async () => {
    let online = true
    const { fs, s, editor, save } = await open({ canSave: () => online })
    await fs.saveFile('b.txt', 'one\r\ntwo\r\n')
    await s.switchTo('b.txt', () => undefined)
    expect(editor.text).toBe('one\ntwo\n')
    await save()
    expect(await fs.loadFile('b.txt')).toBe('one\r\ntwo\r\n')

    online = false
    expect(s.getOpenFile()?.state).toBe('saved')
    await s.switchToBinary('p.png')
    expect(s.getCurrentFile()).toBe('p.png')
    expect(s.getOpenFile()).toBeNull()
  })

  // Two files from Windows that were joined have a byte order mark in the middle.
  test('deleting all that is before a byte order mark can be saved', async () => {
    const { s, editor, save } = await open()
    editor.text = '; notes\n\uFEFF(define x 1)'
    await save()
    editor.text = '\uFEFF(define x 1)'
    await s.switchToBinary('p.png')
    expect(s.getOpenFile()).toBeNull()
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
    const { fs, s, editor, save } = await open()
    await fs.saveFile('other.scm', 'other')
    const go = hold(fs, 'renameFile')
    const renaming = s.renameFile('a.scm', 'b.scm').catch(() => undefined)
    await Promise.resolve()
    editor.text = 'typed meanwhile'
    const switching = s.switchTo('other.scm', () => undefined)
    go(error)
    await Promise.all([renaming, switching])
    await save()

    expect(s.getCurrentFile()).toBe('other.scm')
    expect(await fs.loadFile('other.scm')).toBe('other')
    expect(await fs.loadFile(name)).toBe('typed meanwhile')
  })

  test('a file opened while a delete runs that fails stays apart', async () => {
    const { fs, s, save } = await open()
    await fs.saveFile('other.scm', 'other')
    const go = hold(fs, 'deleteFile')
    const deleting = s.deleteFile('a.scm').catch(() => undefined)
    const switching = s.switchTo('other.scm', () => undefined)
    go(new Error('no'))
    await Promise.all([deleting, switching])
    await save()

    expect(s.getCurrentFile()).toBe('other.scm')
    expect(await fs.loadFile('a.scm')).toBe('one')
  })

  test('a file can be opened while the one with edits is deleted', async () => {
    const { fs, s, editor } = await open()
    await fs.saveFile('other.scm', 'other')
    editor.text = 'not saved yet'
    const go = hold(fs, 'deleteFile')
    const deleting = s.deleteFile('a.scm')
    const switching = s.switchTo('other.scm', () => undefined)
    go()
    await Promise.all([deleting, switching])

    expect(s.getCurrentFile()).toBe('other.scm')
    expect(await fs.fileExists('a.scm')).toBe(false)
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
    const { fs, s, editor, save } = await open({
      onKeptBoth: (...names) => kept.push(names),
    })
    // So that it knows the history of the first file.
    await save()
    await fs.saveFile('a.scm', 'theirs')

    editor.text = 'mine'
    await save()
    editor.text = 'mine, and more'
    await save()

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
    const { fs, editor, save } = await open({ onKeptBoth })
    const write = fs.saveFile.bind(fs)
    vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
      await write(...args)
      throw new Error('connection lost')
    })

    editor.text = 'two'
    await save()
    editor.text = 'three'
    await save()

    expect(await fs.loadFile('a.scm')).toBe('three')
    expect(onKeptBoth).not.toHaveBeenCalled()
  })

  // Undoing brings back the text from before the lost save, but the file may
  // have the text from after it.
  test('undoing after a save that lost its reply is saved too', async () => {
    const { fs, s, editor, save } = await open()
    const write = fs.saveFile.bind(fs)
    vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
      await write(...args)
      throw new Error('connection lost')
    })
    editor.text = 'one, oops'
    await save()

    editor.text = 'one'
    await s.getOpenFile()?.refresh()
    expect(editor.text).toBe('one')
    await save()

    expect(await fs.loadFile('a.scm')).toBe('one')
    expect(s.getCurrentFile()).toBe('a.scm')
  })

  test('only edits that cannot be saved are kept in the browser', async () => {
    let online = true
    const { s, editor } = await open({ canSave: () => online })
    expect(s.getOpenFile()?.state).toBe('saved')
    editor.text = 'two'
    expect(s.getOpenFile()?.state).toBe('saving')

    online = false
    expect(s.getOpenFile()?.state).toBe('kept')
    editor.text = 'one'
    expect(s.getOpenFile()?.state).toBe('saved')
  })

  describe('the history of a file nobody is typing in', () => {
    beforeEach(() => { vi.useFakeTimers() })
    afterEach(() => { vi.useRealTimers() })

    /** A session whose last edit was too soon after the one before to record. */
    async function openAfterTwoEdits() {
      const opened = await open()
      opened.editor.text = 'two'
      await opened.save()
      opened.editor.text = 'three'
      await opened.save()
      return opened
    }

    const recorded = async (fs: FS) =>
      (await loadHistory(fs, 'a.scm')).snapshots.map((sn) => sn.contents)

    test('gets the last edits a little later', async () => {
      const { fs, save } = await openAfterTwoEdits()
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await save()
      expect(await recorded(fs)).toEqual(['three', 'one'])
    })

    // Edits kept in a browser count as saved if they are in the history (#363),
    // but the page that saved these may have closed before it could record them.
    test.each([
      ['opened', (s: FileSession) => s.switchTo('a.scm', () => undefined)],
      ['brought up to date', (s: FileSession) => s.getOpenFile()?.refresh()],
    ])('gets a version from elsewhere that is %s and then replaced', async (_, load) => {
      const { fs, s, editor, save } = await openAfterTwoEdits()
      await fs.saveFile('a.scm', 'theirs')
      await load(s)
      editor.text = 'mine'
      await save()
      expect((await recorded(fs))[0]).toBe('theirs')
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await save()
      expect((await recorded(fs)).slice(0, 2)).toEqual(['mine', 'theirs'])
    })

    // As the editor has them, without the line breaks that Windows puts there.
    test('gets an uploaded file from Windows that nobody edits', async () => {
      const { fs, s, editor, save } = await openAfterTwoEdits()
      await s.replaceFile('a.scm', () => fs.saveFile('a.scm', 'x\r\ny'))
      await s.switchTo('a.scm', () => undefined)
      expect(editor.text).toBe('x\ny')
      await save()
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await save()
      expect((await recorded(fs))[0]).toBe('x\ny')
    })

    test('does not get them on top of newer work from elsewhere', async () => {
      const { fs, save } = await openAfterTwoEdits()
      await fs.saveFile('a.scm', 'theirs')
      vi.advanceTimersByTime(MERGE_WINDOW_MS)
      await save()
      expect(await recorded(fs)).toEqual(['one'])
    })
  })

  test('a renamed file is still checked', async () => {
    const { fs, s, editor, save } = await open()
    await s.renameFile('a.scm', 'b.scm')
    await fs.saveFile('b.scm', 'theirs')

    editor.text = 'mine'
    await save()

    expect(await fs.loadFile('b.scm')).toBe('theirs')
  })

  test('edits made during a save are not lost by switching files', async () => {
    const { fs, s, editor, save } = await open()
    await fs.saveFile('b.scm', 'other')

    editor.text = 'two'
    const saving = save()
    editor.text = 'three'
    await s.switchTo('b.scm', () => undefined)
    await saving

    expect(await fs.loadFile('a.scm')).toBe('three')
  })

  test('takes a newer version if everything here is saved', async () => {
    const { fs, s, editor, save } = await open()
    await s.getOpenFile()?.refresh()
    expect(editor.text).toBe('one')

    await fs.saveFile('a.scm', 'theirs')
    await s.getOpenFile()?.refresh()
    expect(editor.text).toBe('theirs')

    // It is what the next save replaces.
    editor.text = 'theirs, and mine'
    await save()
    expect(await fs.loadFile('a.scm')).toBe('theirs, and mine')
  })

  test('takes nothing over unsaved edits', async () => {
    const { fs, s, editor } = await open()
    await fs.saveFile('a.scm', 'theirs')
    editor.text = 'mine'
    await s.getOpenFile()?.refresh()
    expect(editor.text).toBe('mine')
  })

  // Each time it reads what the file held before that.
  test.each([
    ['typed', () => Promise.resolve()],
    ['typed and saved', (save: () => Promise<void>) => save()],
  ])('takes nothing over edits %s while it looks', async (_, finish) => {
    const { fs, s, editor, save } = await open()
    await fs.saveFile('a.scm', 'theirs')
    await s.getOpenFile()?.refresh()
    const load = fs.loadFile.bind(fs)
    vi.spyOn(fs, 'loadFile').mockImplementationOnce(async (name) => {
      await load(name)
      editor.text = 'mine'
      await finish(save)
      return 'theirs, once more'
    })
    await s.getOpenFile()?.refresh()
    expect(editor.text).toBe('mine')
  })

  test('takes nothing for a file that is being deleted', async () => {
    const { s } = await open()
    const file = s.getOpenFile()
    const deleting = s.deleteFile('a.scm')
    await expect(file?.refresh()).resolves.toBeUndefined()
    await deleting
  })

  test('takes nothing while there is no connection', async () => {
    const { fs, s, editor } = await open({ canSave: () => false })
    await fs.saveFile('a.scm', 'theirs')
    await s.getOpenFile()?.refresh()
    expect(editor.text).toBe('one')
  })
})
