import { beforeEach, describe, expect, test } from 'vitest'
import { localBackend, setBackend } from '../../src/fs'
import type { FS } from '../../src/fs/fs'
import { MockFileSystem } from '../stubs/mock-file-system'
import { emptyFS } from '../stubs/empty-fs'
import { runProgram } from '../harness.js'

// Regression test for #341: a `(import "...")` of a *file* as the last statement
// of a program aborted with
//
//   ICE: Scheduling invariant violated: scheduling completed fibers is
//   disallowed! (Scheduler.schedule)
//
// The ICE was thrown inside a detached promise, so it surfaced as an unhandled
// rejection and the run simply never completed. Imports come first since #868,
// so what is left of the case is a program that is nothing but imports.

let fs: MockFileSystem

beforeEach(async () => {
  fs = await MockFileSystem.create()
  setBackend(localBackend(fs))
})

/** An FS whose every file exists but refuses to load, as a directory would. */
function unreadableFS(): FS {
  return emptyFS({
    fileExists: () => Promise.resolve(true),
    loadFile: () => Promise.reject(new Error('EISDIR')),
  })
}

describe('#341: a file import as the last statement of a program', () => {
  test('completes the program instead of raising a scheduling ICE', async () => {
    await fs.saveFile('mod.scm', '(define-export helper 42)\n')
    expect(await runProgram('(import "mod.scm")')).toEqual([])
  })

  test("binds the module's exports when it is not the last statement", async () => {
    await fs.saveFile('mod.scm', '(define-export helper 42)\n')
    expect(await runProgram('(import "mod.scm")\n(display helper)')).toEqual([
      '42',
    ])
  })

  test('reports the failure and completes when the file cannot be loaded', async () => {
    setBackend(localBackend(unreadableFS()))
    expect(await runProgram('(import "mod.scm")')).toEqual([
      expect.stringContaining('failed to load'),
    ])
  })
})
