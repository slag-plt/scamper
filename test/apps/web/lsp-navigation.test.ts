import type {
  DocumentHighlight,
  InitializeResult,
  Location,
} from 'vscode-languageserver-protocol'
import { describe, expect, test, vi } from 'vitest'
import * as fs from '../../../src/fs'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { definitionAt } from '../../../src/app/web/codemirror/lsp/definition'
import { referencesAt } from '../../../src/app/web/codemirror/lsp/references'
import { documentHighlightsAt } from '../../../src/app/web/codemirror/lsp/highlight'
import { ScamperLanguageServer } from '../../../src/app/web/codemirror/lsp/server'

// Symbol DB + docRegistry are populated by the global test setup.

describe('definitionAt', () => {
  test('jumps to a local parameter binding', async () => {
    // `(lambda (x) x)`: body x (index 12) -> the parameter x (index 9).
    expect(await definitionAt('(lambda (x) x)', 12)).toEqual({ from: 9, to: 10 })
  })

  test('jumps to a top-level definition', async () => {
    const src = '(define foo 1)\n(foo)'
    const useOffset = src.lastIndexOf('foo')
    const defOffset = src.indexOf('foo')
    expect(await definitionAt(src, useOffset)).toEqual({
      from: defOffset,
      to: defOffset + 3,
    })
  })

  test('jumps to a definition in a program that does not parse', async () => {
    const src = '(define foo (if 1))\n(define g (lambda (n) (foo n'
    expect(await definitionAt(src, src.lastIndexOf('foo'))).toEqual({
      from: 8,
      to: 11,
    })
    const param = src.indexOf('(n)') + 1
    expect(await definitionAt(src, src.length)).toEqual({
      from: param,
      to: param + 1,
    })
  })

  test('returns null for a name imported from a file', async () => {
    const files = new MockFileSystem()
    await files.saveFile('utils.scm', '(define-export helper 1)')
    vi.spyOn(fs, 'getFS').mockReturnValue(files)
    const src = '(import "utils.scm")\n(display helper)'
    expect(await definitionAt(src, src.indexOf('helper'))).toBeNull()
    vi.restoreAllMocks()
  })

  test('returns null for a builtin (no in-source definition)', async () => {
    expect(await definitionAt('(car (list 1))', 1)).toBeNull()
  })

  test('returns null for an unbound identifier', async () => {
    expect(await definitionAt('(zzz)', 1)).toBeNull()
  })
})

describe('referencesAt', () => {
  test('finds the declaration and all uses of a binding', async () => {
    const src = '(define x 1)\n(+ x x)'
    const refs = await referencesAt(src, src.indexOf('x'))
    expect(refs.length).toBe(3)
  })

  test('respects shadowing', async () => {
    // The inner lambda binds its own x, so the outer x has only its own site.
    const src = '(define x 1)\n(lambda (x) x)'
    expect((await referencesAt(src, src.indexOf('x'))).length).toBe(1)
  })
})

describe('documentHighlightsAt', () => {
  test('finds the uses of a name in a program that does not parse', async () => {
    const src = '(define x (if 1))\n(define g (lambda (y) (+ x (* x'
    const highlights = await documentHighlightsAt(src, src.lastIndexOf('x'))
    expect(highlights.map((h) => h.write)).toEqual([true, false, false])
  })

  test('flags the binder as write and uses as read', async () => {
    // (lambda (x) (+ x x)): parameter x at index 9, two uses after.
    const highlights = await documentHighlightsAt('(lambda (x) (+ x x))', 15)
    expect(highlights.length).toBe(3)
    const writes = highlights.filter((h) => h.write)
    expect(writes.length).toBe(1)
    expect(writes[0].from).toBe(9)
  })

  test('marks all builtin occurrences as read (no in-buffer binder)', async () => {
    const highlights = await documentHighlightsAt('(+ (+ 1 2) 3)', 1)
    expect(highlights.length).toBe(2)
    expect(highlights.some((h) => h.write)).toBe(false)
  })
})

describe('ScamperLanguageServer: navigation', () => {
  function serve(text: string) {
    const server = new ScamperLanguageServer()
    const sent: { id?: number; result?: unknown }[] = []
    server.setSend((m) => {
      sent.push(JSON.parse(m) as { id?: number; result?: unknown })
    })
    const request = (id: number, method: string, params: unknown) => {
      server.handle(JSON.stringify({ jsonrpc: '2.0', id, method, params }))
    }
    request(1, 'initialize', { capabilities: {} })
    server.handle(
      JSON.stringify({
        jsonrpc: '2.0',
        method: 'textDocument/didOpen',
        params: {
          textDocument: {
            uri: 'inmemory://main.scm',
            languageId: 'scheme',
            version: 1,
            text,
          },
        },
      }),
    )
    /**
     * The `result` of the reply to request `id`, as `unknown`: a JSON-RPC
     * response really is untyped until someone says what it should be, which
     * each assertion below does.
     */
    const reply = (id: number): unknown => {
      const found = sent.find((m) => m.id === id)
      if (found === undefined) throw new Error(`no reply to request ${id}`)
      return found.result
    }
    const flush = () => new Promise((resolve) => setTimeout(resolve, 20))
    return { request, reply, flush }
  }

  test('advertises definition, references, and document-highlight capabilities', () => {
    const { reply } = serve('')
    const caps = (reply(1) as InitializeResult).capabilities
    expect(caps.definitionProvider).toBe(true)
    expect(caps.referencesProvider).toBe(true)
    expect(caps.documentHighlightProvider).toBe(true)
  })

  test('answers a definition request with a Location', async () => {
    const { request, reply, flush } = serve('(lambda (x) x)')
    request(2, 'textDocument/definition', {
      textDocument: { uri: 'inmemory://main.scm' },
      position: { line: 0, character: 12 },
    })
    await flush()
    expect((reply(2) as Location).range.start.character).toBe(9)
  })

  test('answers a references request with all sites', async () => {
    const { request, reply, flush } = serve('(define x 1)\n(+ x x)')
    request(3, 'textDocument/references', {
      textDocument: { uri: 'inmemory://main.scm' },
      position: { line: 0, character: 8 },
      context: { includeDeclaration: true },
    })
    await flush()
    expect((reply(3) as Location[]).length).toBe(3)
  })

  test('answers a document-highlight request with kinds', async () => {
    const { request, reply, flush } = serve('(lambda (x) (+ x x))')
    request(4, 'textDocument/documentHighlight', {
      textDocument: { uri: 'inmemory://main.scm' },
      position: { line: 0, character: 15 },
    })
    await flush()
    const kinds = (reply(4) as DocumentHighlight[]).map((h) => h.kind)
    expect(kinds.length).toBe(3)
    expect(kinds.filter((k) => k === 3).length).toBe(1) // one Write (the binder)
    expect(kinds.filter((k) => k === 2).length).toBe(2) // two Read (uses)
  })
})
