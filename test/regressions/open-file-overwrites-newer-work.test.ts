import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { FileSession } from '../../src/app/web/file-session'
import { ServerFileSystem } from '../../src/fs/server'
import { ServerHistory } from '../../src/history/server'
import { MemoryFileStore } from '../../server/src/store'
import { MemoryHistoryStore } from '../../server/src/history-store'
import { answer, BASE_URL, USER } from '../stubs/file-server'

// Regression for issue #884: a file left open on one computer was saved over the
// newer version from another. Autosave wrote it every few seconds whether or not
// it had changed, and the server took whatever it was sent.

const stores = { files: new MemoryFileStore(), history: new MemoryHistoryStore() }

/** A computer with `lab.scm` open. */
class Computer {
  text = ''
  online = true
  /** Each file that changed elsewhere, with the name its text here moved to. */
  kept: string[][] = []
  readonly session = new FileSession(
    ServerFileSystem.create(BASE_URL),
    ServerHistory.create(BASE_URL),
    { getDoc: () => this.text, isEditorLoaded: () => true },
    {
      canSave: () => this.online,
      onKeptBoth: (filename, copy) => this.kept.push([filename, copy]),
    },
  )

  static async open(): Promise<Computer> {
    const computer = new Computer()
    await computer.session.switchTo('lab.scm', (text) => { computer.text = text })
    return computer
  }
}

/** @returns every file on the server, by name. */
async function onServer(): Promise<Record<string, string>> {
  const files = await stores.files.list(USER)
  return Object.fromEntries(files.map((f) => [f.name, f.preview ?? '']))
}

beforeEach(async () => {
  vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
    answer(stores, input, init))
  for (const { name } of await stores.files.list(USER)) {
    await stores.files.remove(USER, name)
  }
  await stores.files.write(USER, 'lab.scm', new TextEncoder().encode('start'))
})

afterEach(() => { vi.unstubAllGlobals() })

test('a computer that nobody types on leaves newer work alone', async () => {
  const lab = await Computer.open()
  const home = await Computer.open()
  home.text = 'start, and an evening of work'
  await home.session.save()

  await lab.session.save()
  await lab.session.leaveCurrentFile()

  expect(await onServer()).toEqual({ 'lab.scm': 'start, and an evening of work' })
  expect(lab.kept).toEqual([])
})

test('when both computers changed the file, both versions are kept', async () => {
  const lab = await Computer.open()
  const home = await Computer.open()
  home.text = 'from home'
  await home.session.save()

  lab.text = 'from the lab'
  await lab.session.save()

  expect(await onServer()).toEqual({
    'lab.scm': 'from home',
    'lab (from this browser).scm': 'from the lab',
  })
  expect(lab.kept).toEqual([['lab.scm', 'lab (from this browser).scm']])
})

test('coming back online does not overwrite newer work', async () => {
  const lab = await Computer.open()
  lab.online = false
  lab.text = 'written offline'
  await lab.session.save()

  const home = await Computer.open()
  home.text = 'from home'
  await home.session.save()

  lab.online = true
  await lab.session.save()

  expect(await onServer()).toEqual({
    'lab.scm': 'from home',
    'lab (from this browser).scm': 'written offline',
  })
})
