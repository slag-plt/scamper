import { afterEach, describe, expect, test, vi } from 'vitest'
import { completionsFor } from '../../src/app/web/codemirror/lsp/completion'
import { lookupFunctionDoc, lookupModuleDoc } from '../../src/app/web/codemirror/lsp/docs'
import * as fs from '../../src/fs'
import { ScamperDiagnostic } from '../../src/scheme/diagnostic'
import { expandProgram } from '../../src/scheme/expansion'
import { parseProgramFromSource } from '../../src/scheme/lezer-bridge'
import { scopeCheckProgram } from '../../src/scheme/scope'
import * as SymbolDB from '../../src/scheme/symbol-db'

// https://github.com/slag-plt/scamper/issues/878
//
// The checker kept the names of files and libraries in one table, by name. So
// importing a file called `image` replaced the names of the `image` library,
// for every program until the page was reloaded.

const FILES: Record<string, string> = {
  image: '(define-export mine 1)',
  prelude: '(define-export mine 1)',
  drawing: '(define-export circle 1)',
  'lab.scm': '(import image)\n(export circle)',
}

function mockFiles(): void {
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in FILES),
    loadFile: (f: string) => Promise.resolve(FILES[f]),
  } as unknown as ReturnType<typeof fs.getFS>)
}

/** @returns the editor's warnings about `src` */
async function warnings(src: string): Promise<string[]> {
  mockFiles()
  const diagnostics: ScamperDiagnostic[] = []
  await scopeCheckProgram(diagnostics, expandProgram(parseProgramFromSource(diagnostics, src)))
  return diagnostics.map((d) => d.message)
}

afterEach(() => {
  vi.restoreAllMocks()
})

const CIRCLE = '(circle 5 "solid" "red")'

describe('a file with the name of a library is another module (#878)', () => {
  test('a program can import both, in either order', async () => {
    const use = `(display mine)\n(display ${CIRCLE})`
    expect(await warnings(`(import "image")\n(import image)\n${use}`)).toEqual([])
    expect(await warnings(`(import image)\n(import "image")\n${use}`)).toEqual([])
    expect(await warnings(`(import "image" i)\n(import image)\n(display i.mine)\n${CIRCLE}`))
      .toEqual([])
  })

  test('the file has only its own names', async () => {
    expect(await warnings(`(import "image")\n${CIRCLE}`))
      .toEqual(['circle is not defined. Add (import image) to use it.'])
  })

  test('other programs still see the library', async () => {
    await warnings('(import "image")\nmine')
    expect(await warnings(`(import image)\n${CIRCLE}`)).toEqual([])
    expect(await warnings(`(import "lab.scm")\n${CIRCLE}`)).toEqual([])
  })

  test('and the prelude, which every program has', async () => {
    expect(await warnings('(import "prelude")\n(+ mine 1)')).toEqual([])
    expect(await warnings('(+ 1 2)')).toEqual([])
  })

  test('the two cannot share an alias', async () => {
    expect(await warnings('(import image i)\n(import "image" i)'))
      .toEqual(["Qualified name 'i' is already bound to module 'image'"])
  })
})

describe('suggestions and documentation tell the file from the library (#878)', () => {
  /** @returns the names suggested at the end of `src` */
  const suggested = async (src: string) => {
    mockFiles()
    return (await completionsFor(src, src.length)).map((item) => item.label)
  }

  test('suggestions', async () => {
    expect(await suggested('(import "image" i)\ni.')).toEqual(['i.mine'])
    expect(await suggested('(import image i)\ni.')).toContain('i.circle')
    expect(await suggested('(import "image")\n(import image)\n('))
      .toEqual(expect.arrayContaining(['mine', 'circle', 'map']))
  })

  test('the documentation of a suggestion', async () => {
    mockFiles()
    const documented = async (src: string) =>
      (await completionsFor(src, src.length)).find((item) => item.label === 'd.circle')?.detail
    expect(await documented('(import drawing d)\nd.')).toContain('circle')
    expect(await documented('(import "drawing" d)\nd.')).toBeUndefined()
  })

  test('documentation', async () => {
    expect(await lookupFunctionDoc('(import image i)', 'i.circle', 0)).toBeDefined()
    expect(await lookupFunctionDoc('(import "image" i)', 'i.circle', 0)).toBeUndefined()
    expect(lookupModuleDoc('(import image i)', 'i', 14)).toBeDefined()
    expect(lookupModuleDoc('(import "image" i)', 'i', 16)).toBeUndefined()
  })
})

test('a check does not lose a warning because another load of the file has begun', async () => {
  const src = '(import "bad.scm")'
  const files: Record<string, string> = { 'bad.scm': '(import "ok.scm")\n(export nope)', 'ok.scm': '' }
  let other: Promise<unknown> | undefined
  let finishOther = () => { /* set once the other load has begun */ }
  vi.spyOn(fs, 'getFS').mockReturnValue({
    loadFile: (f: string) => Promise.resolve(files[f]),
    // Asked once the check has loaded the files. Another load, as for a
    // suggestion, then gets as far as what bad.scm imports, and waits there.
    fileExists: () => new Promise((resolve) => {
      vi.spyOn(fs, 'getFS').mockReturnValue({
        loadFile: (f: string) => f === 'bad.scm'
          ? Promise.resolve(files[f])
          : new Promise((loaded) => {
            finishOther = () => { loaded('') }
            resolve(true)
          }),
      } as unknown as ReturnType<typeof fs.getFS>)
      other = SymbolDB.loadTransitiveImports(parseProgramFromSource([], src))
    }),
  } as unknown as ReturnType<typeof fs.getFS>)
  const diagnostics: ScamperDiagnostic[] = []
  await scopeCheckProgram(diagnostics, parseProgramFromSource([], src))
  finishOther()
  await other
  expect(diagnostics.map((d) => d.message)).toEqual(["Could not load module 'bad.scm'"])
})
