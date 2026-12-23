import { beforeEach, describe, expect, test } from 'vitest'
import { localBackend, setBackend } from '../../src/fs'
import type { FS } from '../../src/fs/fs'
import { ScamperError } from '../../src/lpm'
import { emptyFS } from '../stubs/empty-fs'
import { MockFileSystem } from '../stubs/mock-file-system'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/812
//
// `with-file` passed on whatever the file system threw. For an image that was
// `x.png holds bytes rather than text: use loadBytes/saveBytes`, which names two
// functions of the runtime, and for a directory it was Node's EISDIR. The `file`
// library already replaced both, so the two now say the same thing.

beforeEach(async () => {
  const fs = await MockFileSystem.create()
  await fs.saveBytes('x.png', new Uint8Array([0x89, 0x50, 0x4e, 0x47]))
  await fs.saveFile('notes.txt', 'hello')
  setBackend(localBackend(fs))
})

/** A file system where every file exists, but reading one fails with `error`. */
const unreadableFS = (error: Error): FS =>
  emptyFS({
    fileExists: () => Promise.resolve(true),
    loadFile: () => Promise.reject(error),
  })

describe('#812: with-file on a file that cannot be read', () => {
  test('an image', async () => {
    expect(await runProgram('(with-file "x.png" (lambda (s) s))')).toEqual([
      'Runtime error [1:1-1:34]: Could not read the file "x.png"',
    ])
  })

  test('says what file->string says', async () => {
    const [viaWithFile] = await runProgram('(with-file "x.png" (lambda (s) s))', {
      stripRanges: true,
    })
    const [viaFileLibrary] = await runProgram(
      '(import file)\n(file->string "x.png")',
      { stripRanges: true },
    )
    expect(viaWithFile).toBe(viaFileLibrary)
  })

  test("a failure in the host's own words", async () => {
    setBackend(
      localBackend(
        unreadableFS(new Error('EISDIR: illegal operation on a directory, read')),
      ),
    )
    expect(await runProgram('(with-file "dir" (lambda (s) s))')).toEqual([
      'Runtime error [1:1-1:32]: Could not read the file "dir"',
    ])
  })

  test('a failure already worded for a student is kept', async () => {
    setBackend(
      localBackend(unreadableFS(new ScamperError('Runtime', 'You are signed out'))),
    )
    expect(await runProgram('(with-file "a.txt" (lambda (s) s))')).toEqual([
      'Runtime error [1:1-1:34]: You are signed out',
    ])
  })
})

describe('#812: the rest of with-file is unchanged', () => {
  test('a text file', async () => {
    expect(await runProgram('(with-file "notes.txt" string-length)')).toEqual([
      '5',
    ])
  })

  test('a file that does not exist', async () => {
    expect(await runProgram('(with-file "none.png" (lambda (s) s))')).toEqual([
      'Runtime error [1:1-1:37]: File "none.png" does not exist',
    ])
  })
})
