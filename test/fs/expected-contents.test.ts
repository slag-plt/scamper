import { afterEach, describe, expect, test, vi } from 'vitest'
import { FileChangedError, fingerprint, type FS } from '../../src/fs/fs'
import { ServerFileSystem } from '../../src/fs/server'
import { MemoryFileStore } from '../../server/src/store'
import { MemoryHistoryStore } from '../../server/src/history-store'
import { answer, BASE_URL } from '../stubs/file-server'
import { MockFileSystem } from '../stubs/mock-file-system'

// A save that says what it expects to replace (#884), against the server, and
// the mock file system, which has to do the same for tests that depend on it.

afterEach(() => { vi.unstubAllGlobals() })

const fileSystems: Record<string, () => Promise<FS>> = {
  mock: () => MockFileSystem.create(),
  server: () => {
    const stores = { files: new MemoryFileStore(), history: new MemoryHistoryStore() }
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      answer(stores, input, init))
    return Promise.resolve(ServerFileSystem.create(BASE_URL))
  },
}

describe.each(Object.entries(fileSystems))('the %s file system', (_, create) => {
  test('saves over what it expects', async () => {
    const fs = await create()
    await fs.saveFile('a.scm', 'one')
    await fs.saveFile('a.scm', 'two', 'one')
    expect(await fs.loadFile('a.scm')).toBe('two')
  })

  test('refuses to save over anything else', async () => {
    const fs = await create()
    await fs.saveFile('a.scm', 'theirs')
    await expect(fs.saveFile('a.scm', 'mine', 'one')).rejects.toThrow(FileChangedError)
    expect(await fs.loadFile('a.scm')).toBe('theirs')
  })

  test('saves a file that is gone', async () => {
    const fs = await create()
    await fs.saveFile('a.scm', 'mine', 'one')
    expect(await fs.loadFile('a.scm')).toBe('mine')
  })

  test('saves over anything if it expects nothing', async () => {
    const fs = await create()
    await fs.saveFile('a.scm', 'theirs')
    await fs.saveFile('a.scm', 'mine')
    expect(await fs.loadFile('a.scm')).toBe('mine')
  })

  // An empty text is as good an expectation as any other.
  test('can expect an empty file', async () => {
    const fs = await create()
    await fs.saveFile('a.scm', '')
    await fs.saveFile('a.scm', 'one', '')
    await expect(fs.saveFile('a.scm', 'two', '')).rejects.toThrow(FileChangedError)
  })
})

test.each(['\uFEFFone', '\uFEFF\uFEFFone', 'half \uD83D a character'])(
  'the server knows text again that it does not store as it is: %j', async (text) => {
    const fs = await fileSystems.server()
    await fs.saveFile('a.scm', text)
    await fs.saveFile('a.scm', 'two', text)
    expect(await fs.loadFile('a.scm')).toBe('two')
  })

describe('fingerprint', () => {
  test('is the same for the same text only', () => {
    const texts = ['', 'a', 'b', 'ab', 'ba', 'a\n', 'λ', 'é', 'a'.repeat(5000)]
    expect(new Set(texts.map(fingerprint)).size).toBe(texts.length)
    expect(texts.map(fingerprint)).toEqual(texts.map(fingerprint))
  })

  // The browser and the server each work it out, and an old browser can meet a
  // new server, so it may never change.
  test('does not change between versions', () => {
    expect(fingerprint('(display "λ")\n')).toBe('f-1dnid2v-4pyjkl')
  })

  // Reading a file drops the mark, so text with one and the file that it was
  // saved in would differ forever, with a new copy at every save.
  test('ignores a byte order mark at the start', () => {
    expect(fingerprint('\uFEFFa')).toBe(fingerprint('a'))
    expect(fingerprint('\uFEFF\uFEFFa')).toBe(fingerprint('a'))
    expect(fingerprint('a\uFEFF')).not.toBe(fingerprint('a'))
  })

  test('is safe in a header', () => {
    expect(fingerprint('"λ"\n')).toMatch(/^[0-9a-z-]+$/)
  })

  test('is not fooled by one changed character anywhere', () => {
    const text = '(define square (lambda (n) (* n n)))\n'.repeat(20)
    const texts = new Set([text])
    for (let i = 0; i < text.length; i++) {
      for (const c of ['x', ' ', '1']) {
        texts.add(text.slice(0, i) + c + text.slice(i + 1))
      }
    }
    expect(new Set(Array.from(texts, fingerprint)).size).toBe(texts.size)
  })
})
