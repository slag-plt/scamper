import { beforeAll, beforeEach, describe, expect, test } from 'vitest'
import * as L from '../../src/lpm'
import { builtinLibs } from '../../src/lib'
import { localBackend, setBackend } from '../../src/fs'
import { MockFileSystem } from '../stubs/mock-file-system'
import { reductionTrace } from '../harness.js'

// #737 and #758 restored trace steps lost when a library function's contract
// wrapper frame ended: on a minor `pop-scope` for an optional parameter, and
// on the resume of a blocking primitive. Since #734 a call that passes its
// checks skips the wrapper, so their own tests no longer reach that frame. The
// wrapper still runs for any contract that cannot be checked natively, so the
// same traces are pinned here with every library contract checked by its
// wrapper alone.

beforeAll(() => {
  // A wrapper with no spec is never checked natively. The copies a program
  // imports are made from these, after this runs, so they have none either.
  // Confined to this file: vitest gives each test file its own modules.
  for (const mod of builtinLibs.values()) {
    for (const v of mod.bindings.values()) {
      if (L.isClosure(v)) { v.contract = undefined }
    }
  }
})

beforeEach(async () => {
  const fs = await MockFileSystem.create()
  setBackend(localBackend(fs))
  await fs.saveFile('data.txt', 'hello world\n')
})

describe('a wrapper frame that ends takes a trace step', () => {
  test('on a pop-scope, for an optional parameter (#737)', async () => {
    expect(
      await reductionTrace('(substring (substring (substring "abcdefgh" 1) 1) 1)'),
    ).toEqual([
      '(substring (substring (substring "abcdefgh" 1) 1) 1)',
      '(substring (substring "bcdefgh" 1) 1)',
      '(substring "cdefgh" 1)',
      '"defgh"',
    ])
  })

  test('on the resume of a blocking primitive (#758)', async () => {
    expect(
      await reductionTrace(
        '(import file)\n(string-length (file->string "data.txt"))',
      ),
    ).toEqual([
      '(string-length (file->string "data.txt"))',
      '(string-length "hello world\\n")',
      '12',
    ])
  })

  test('with no duplicate when the call stands alone', async () => {
    expect(
      await reductionTrace('(import file)\n(file->string "data.txt")'),
    ).toEqual(['(file->string "data.txt")', '"hello world\\n"'])
  })
})
