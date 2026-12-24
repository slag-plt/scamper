import { afterEach, describe, expect, test, vi } from 'vitest'
import * as fs from '../../src/fs'
import { ScamperDiagnostic } from '../../src/scheme/diagnostic'
import { expandProgram } from '../../src/scheme/expansion'
import { parseProgramFromSource } from '../../src/scheme/lezer-bridge'
import { scopeCheckProgram } from '../../src/scheme/scope'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/869
//
// Exporting a name that a file only imported, or one that is defined nowhere,
// was silently ignored. The program that used the name then failed instead.

function mockFiles(files: Record<string, string>): void {
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in files),
    loadFile: (f: string) => Promise.resolve(files[f]),
  } as unknown as ReturnType<typeof fs.getFS>)
}

/** Runs `src`, its imports read from `files`, by name. */
function run(files: Record<string, string>, src: string): Promise<string[]> {
  mockFiles(files)
  return runProgram(src)
}

/** @returns the editor's warnings about `src` */
async function warnings(files: Record<string, string>, src: string): Promise<string[]> {
  mockFiles(files)
  const diagnostics: ScamperDiagnostic[] = []
  await scopeCheckProgram(diagnostics, expandProgram(parseProgramFromSource(diagnostics, src)))
  return diagnostics.map((d) => d.message)
}

afterEach(() => {
  vi.restoreAllMocks()
})

const A = '(define-export name (lambda () "a"))'

describe('a file can export a name that it imported (#869)', () => {
  const files = {
    'a.scm': A,
    'b.scm': '(import "a.scm")\n(export name)',
    'c.scm': '(import "b.scm")\n(export name)',
  }

  test('from another file, however many files pass it on', async () => {
    expect(await run(files, '(import "b.scm")\n(name)')).toEqual(['"a"'])
    expect(await run(files, '(import "c.scm")\n(name)')).toEqual(['"a"'])
    expect(await run(files, '(import "c.scm" c)\n(c.name)')).toEqual(['"a"'])
    expect(await warnings(files, '(import "c.scm")\n(name)')).toEqual([])
    expect(await warnings(files, '(import "c.scm" c)\n(c.name)')).toEqual([])
  })

  test('from a library, or the prelude', async () => {
    const lab = { 'lab.scm': '(import music)\n(export pitch? map)' }
    const src = '(import "lab.scm" lab)\n(lab.pitch? "A")\n(lab.map lab.pitch? (list 1))'
    expect(await run(lab, src)).toEqual(['#t', '(list #f)'])
    expect(await warnings(lab, src)).toEqual([])
  })

  test('but only if it lists the name', async () => {
    const quiet = { 'a.scm': A, 'b.scm': '(import "a.scm")\n(define-export x 1)' }
    expect(await run(quiet, '(import "b.scm")\n(name)'))
      .toEqual(['Runtime error [2:2-2:5]: Variable not found: name'])
    expect(await warnings(quiet, '(import "b.scm")\n(name)'))
      .toEqual(["Undefined variable 'name'"])
  })

  test('and it is the newest meaning that the name has in the file', async () => {
    const two = {
      'a.scm': A,
      'z.scm': '(define-export name (lambda () "z"))',
      'last.scm': '(import "a.scm")\n(import "z.scm")\n(export name)',
      'own.scm': '(import "a.scm")\n(export name)\n(define name (lambda () "own"))',
    }
    expect(await run(two, '(import "last.scm")\n(name)')).toEqual(['"z"'])
    expect(await warnings(two, '(import "z.scm")\n(import "last.scm")')).toEqual([])
    expect(await run(two, '(import "own.scm")\n(name)')).toEqual(['"own"'])
  })

  test('without a warning in the file itself', async () => {
    expect(await warnings(files, files['b.scm'])).toEqual([])
  })
})

describe('one thing imported by two routes is not defined twice (#869)', () => {
  const files = {
    'a.scm': A,
    'b.scm': '(import "a.scm")\n(import image)\n(export name circle)',
    'c.scm': '(import "b.scm")\n(export name)',
    'other.scm': '(define-export name 1)',
    'own.scm': '(import "a.scm")\n(define-export name 1)',
  }
  const twice = "Global variable 'name' is already defined"

  test('whichever route comes first', async () => {
    expect(await warnings(files, '(import "a.scm")\n(import "b.scm")')).toEqual([])
    expect(await warnings(files, '(import "c.scm")\n(import "a.scm")')).toEqual([])
    expect(await warnings(files, '(import image)\n(import "b.scm")')).toEqual([])
  })

  test('or by way of two libraries that share it', async () => {
    const shared = {
      'h.scm': '(import html)\n(export button?)',
      'r.scm': '(import reactive)\n(export button?)',
    }
    expect(await warnings(shared, '(import "h.scm")\n(import "r.scm")')).toEqual([])
  })

  test('but two different things with one name still are', async () => {
    expect(await warnings(files, '(import "b.scm")\n(import "other.scm")')).toEqual([twice])
    expect(await warnings(files, '(import "a.scm")\n(import "own.scm")')).toEqual([twice])
  })
})

describe('exporting a name that is not defined is an error (#869)', () => {
  const files = { 'b.scm': '(define-export x 1)\n(export x nope)' }

  test('when the file is imported, and the program does not run', async () => {
    const error = ['Runtime error [b.scm 2:1-2:15]: Cannot export "nope": it is not defined']
    expect(await run(files, '(import "b.scm")\n(display 1)')).toEqual(error)
    expect(await run(files, '(import "b.scm" b)\n(display b.x)')).toEqual(error)
  })

  test('which the editor warns of in the program, too', async () => {
    const deeper = { ...files, 'c.scm': '(import "b.scm")\n(export x)' }
    expect(await warnings(deeper, '(import "b.scm")\nx')).toEqual(["Could not load module 'b.scm'"])
    expect(await warnings(deeper, '(import "b.scm" b)\nb.x')).toEqual(["Could not load module 'b.scm'"])
    expect(await warnings(deeper, '(import "c.scm")\nx'))
      .toEqual(["Could not load module 'b.scm' (imported by 'c.scm')"])
  })

  test('even if the definition is behind an alias', async () => {
    const behind = { 'a.scm': A, 'b.scm': '(import "a.scm" a)\n(export name)' }
    expect(await run(behind, '(import "b.scm")\n(display 1)'))
      .toEqual(['Runtime error [b.scm 2:1-2:13]: Cannot export "name": it is not defined'])
    expect(await warnings(behind, behind['b.scm']))
      .toEqual(["Exporting undefined variable 'name'"])
    expect(await warnings(behind, '(import "b.scm")\nname'))
      .toEqual(["Could not load module 'b.scm'", "Undefined variable 'name'"])
  })

  test('but not when the file is run by itself, where the editor warns', async () => {
    expect(await run({}, '(export nope)\n(display 1)')).toEqual(['1'])
    expect(await warnings({}, '(export nope)')).toEqual(["Exporting undefined variable 'nope'"])
  })
})
