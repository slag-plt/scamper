import { afterEach, describe, expect, test, vi } from 'vitest'
import type { Hover } from 'vscode-languageserver-protocol'
import { LSPClient } from '@codemirror/lsp-client'
import { analyze } from '../../src/app/web/codemirror/lsp/diagnostics'
import { ScamperLanguageServer } from '../../src/app/web/codemirror/lsp/server'
import { createInProcessTransport } from '../../src/app/web/codemirror/lsp/transport'
import * as fs from '../../src/fs'
import { builtinLibs, libraryIncludes } from '../../src/lib'
import { runProgram } from '../harness.js'

// The editor said "Undefined variable 'circle'" and the output "Variable not
// found: circle". Neither said that an import was missing.

afterEach(() => { vi.restoreAllMocks() })

/** What the editor says of each program, and the output of running it. */
const CASES: [src: string, message: string][] = [
  ['(circle 50 "solid" "red")', 'circle is not defined. Add (import image) to use it.'],
  // `color`, `drawing` and `scene` have these, and `image` includes all three.
  ['(rgb 1 2 3)', 'rgb is not defined. Add (import image) to use it.'],
  ['(scene? 1)', 'scene? is not defined. Add (import image) to use it.'],
  ['(play-composition 1)', 'play-composition is not defined. Add (import music) to use it.'],
  // Two libraries have it, and neither includes the other.
  ['(button? 1)', 'button? is not defined. Add (import html) or (import reactive) to use it.'],
  ['(nosuchname 1)', 'nosuchname is not defined.'],
  ['(import music)\n(circle 1)', 'circle is not defined. Add (import image) to use it.'],
  ['(import image img)\n(circle 1)', 'circle is not defined. Write img.circle to use it.'],
  ['(import image a)\n(import drawing b)\n(circle 1)',
    'circle is not defined. Write a.circle or b.circle to use it.'],
  // A name that only ends the same way is another one.
  ['(import image img)\n(ircle 1)', 'ircle is not defined.'],
]

describe('a name that is not defined', () => {
  test.each(CASES)('the editor and the output say the same of %j', async (src, message) => {
    expect((await analyze(src)).map((d) => d.message)).toEqual([message])
    expect(await runProgram(src, { stripRanges: true })).toEqual([`Runtime error: ${message}`])
  })

  test('a file imported under another name', async () => {
    vi.spyOn(fs, 'getFS').mockReturnValue({
      fileExists: (f: string) => Promise.resolve(f === 'mine.scm'),
      loadFile: () => Promise.resolve('(define-export helper 1)'),
    } as unknown as ReturnType<typeof fs.getFS>)
    const src = '(import "mine.scm" m)\nhelper'
    const message = 'helper is not defined. Write m.helper to use it.'
    expect((await analyze(src)).map((d) => d.message)).toEqual([message])
    expect(await runProgram(src, { stripRanges: true })).toEqual([`Runtime error: ${message}`])
  })

  test('following the advice defines it, for every name in a library', async () => {
    const wrong: string[] = []
    const always = ['runtime', 'prelude'].map((lib) => builtinLibs.get(lib)?.bindings)
    const names = new Set([...builtinLibs.values()].flatMap((lib) => [...lib.bindings.keys()]))
    for (const name of [...names].filter((x) => !always.some((lib) => lib?.has(x)))) {
      const [found] = await analyze(name)
      const imports = [...found.message.matchAll(/\(import \w[\w-]*\)/g)].map(([line]) => line)
      if (imports.length === 0) wrong.push(name)
      for (const line of imports) {
        if ((await analyze(`${line}\n${name}`)).length > 0) wrong.push(`${line} ${name}`)
      }
      if ([...libraryIncludes.values()].flat().some((lib) => imports.includes(`(import ${lib})`))) {
        wrong.push(`${name}: ${imports.join(' ')}`)
      }
    }
    expect(wrong).toEqual([])
  })
})

describe('hovering over it', () => {
  /** @returns what hovering over the start of `(circle 1)` says, in a file or in a REPL cell */
  async function hover(isCell: boolean): Promise<string> {
    const server = new ScamperLanguageServer()
    const client = new LSPClient().connect(createInProcessTransport(server))
    await client.initializing
    const uri = 'inmemory://main.scm'
    if (isCell) server.setContext(uri, '(import music)')
    client.notification('textDocument/didOpen', {
      textDocument: { uri, languageId: 'scheme', version: 1, text: '(circle 1)' },
    })
    const result = await client.request<unknown, Hover>('textDocument/hover', {
      textDocument: { uri }, position: { line: 0, character: 2 },
    })
    return JSON.stringify(result.contents)
  }

  test('a file already says how to get it, in the warning at the same place', async () => {
    const text = await hover(false)
    expect(text).toContain('(circle diameter fill color')
    expect(text).not.toContain('to use it.')
  })

  test('a REPL cell has no warnings, so its popup says so', async () => {
    expect(await hover(true)).toContain('Add (import image) to use it.')
  })
})
