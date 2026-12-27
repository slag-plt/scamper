import { beforeEach, describe, expect, test, vi } from 'vitest'
import * as FS from '../../../src/fs'
import { FileChangedError } from '../../../src/fs/fs'
import { FileSession, UnsavedEditsError } from '../../../src/app/web/file-session'
import { saveKeepingBoth } from '../../../src/app/web/keep-both'
import { withOpenFile } from '../../../src/app/web/with-open-file'
import { editTo } from '../../../src/live/text'
import { MockFileSystem } from '../../stubs/mock-file-system'

let storage: MockFileSystem
let session: FileSession
let fs: FS.t

const open = (name: string) => session.switchTo(name, () => undefined)
const typed = () => session.getOpenFile()?.text.toString()

function type(contents: string) {
  const file = session.getOpenFile()
  if (file !== null) editTo(file.text, contents)
}

beforeEach(async () => {
  storage = new MockFileSystem()
  session = new FileSession(FS.localBackend(storage))
  fs = withOpenFile(storage, () => session.getOpenFile(), type)
  for (const name of ['open.scm', 'other.scm', '.hidden']) await storage.saveFile(name, 'stored')
  await open('open.scm')
  type('typed')
})

describe('the open file', () => {
  test('is read as it is in the editor', async () => {
    expect(await fs.loadFile('open.scm')).toBe('typed')
    expect(new TextDecoder().decode(await fs.loadBytes('open.scm'))).toBe('typed')
    expect(await storage.loadFile('open.scm')).toBe('stored')
  })

  test('is there, although another computer has deleted it', async () => {
    await storage.deleteFile('open.scm')
    expect(await fs.fileExists('open.scm')).toBe(true)
  })

  test('is written in the editor, and in storage by the time that is done', async () => {
    await fs.saveFile('open.scm', 'written')
    expect(typed()).toBe('written')
    expect(await storage.loadFile('open.scm')).toBe('written')
  })

  test('says so when it cannot be stored, and keeps what was written', async () => {
    vi.spyOn(storage, 'saveFile').mockRejectedValueOnce(new Error('no'))
    await expect(fs.saveFile('open.scm', 'written')).rejects.toThrow(UnsavedEditsError)
    expect(typed()).toBe('written')
  })

  test('is not replaced by what expected something else in it', async () => {
    await expect(fs.saveFile('open.scm', 'written', 'stored')).rejects.toThrow(FileChangedError)
    expect(typed()).toBe('typed')
    await fs.saveFile('open.scm', 'a\r\nb', 'typed')
    await fs.saveFile('open.scm', 'c', 'a\r\nb')
    expect(typed()).toBe('c')
  })

  test('keeps its text when a file of the same name is copied into the account', async () => {
    const copy = await saveKeepingBoth(fs, 'open.scm', 'from before')
    expect(copy).not.toBe('open.scm')
    expect(typed()).toBe('typed')
    expect(await storage.loadFile(copy)).toBe('from before')
  })
})

describe('any other file', () => {
  test('is read and written in storage', async () => {
    expect(await fs.loadFile('other.scm')).toBe('stored')
    await fs.saveFile('other.scm', 'written')
    expect(await storage.loadFile('other.scm')).toBe('written')
    expect(await fs.fileExists('none.scm')).toBe(false)
    expect(typed()).toBe('typed')
  })

  test('also if it was open until just now', async () => {
    await open('other.scm')
    await fs.saveFile('open.scm', 'written')
    expect(await storage.loadFile('open.scm')).toBe('written')
    expect(typed()).toBe('stored')
  })

  test('also while it is still opening', async () => {
    const opening = open('other.scm')
    expect(await fs.loadFile('other.scm')).toBe('stored')
    await opening
  })

  test('also if it is open for looking at only', async () => {
    await open('.hidden')
    await fs.saveFile('.hidden', 'written')
    expect(await fs.loadFile('.hidden')).toBe('written')
    // Which one sees at once.
    expect(typed()).toBe('written')
  })
})
