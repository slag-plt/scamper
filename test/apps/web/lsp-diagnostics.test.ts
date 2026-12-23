import type { Diagnostic } from 'vscode-languageserver-protocol'
import { describe, expect, test } from 'vitest'
import { computeDiagnostics } from '../../../src/app/web/codemirror/lsp/diagnostics'
import { ScamperLanguageServer } from '../../../src/app/web/codemirror/lsp/server'
import { computeLineStarts } from '../../../src/app/web/codemirror/lsp/positions'
import { mkLoc, mkRange, noRange, ScamperError } from '../../../src/lpm'

// docRegistry + symbol DB are populated by the global test setup.

describe('computeDiagnostics', () => {
  test('reports an undefined variable', async () => {
    const src = '(+ zzz 1)'
    const diags: Diagnostic[] = await computeDiagnostics(
      src,
      computeLineStarts(src),
    )
    expect(diags.length).toBeGreaterThan(0)
    expect(diags[0].message).toMatch(/zzz/i)
  })

  test('reports a syntax error along with what else is wrong', async () => {
    const src = '(define f (g 1)\n(+ zzz 1)\n(define g 5)'
    const messages = (await computeDiagnostics(src, computeLineStarts(src))).map(
      (d) => d.message,
    )
    expect(messages).toContain('This "(" is never closed.')
    expect(messages).toContain("Undefined variable 'zzz'")
    expect(messages).not.toContain("Undefined variable 'g'")
  })

  test('keeps every range in the document', async () => {
    const src = '(define f 1)\n(define f (lambda (n n)'
    const ds = await computeDiagnostics(src, computeLineStarts(src))
    expect(ds.length).toBeGreaterThan(2)
    for (const { range } of ds) {
      expect(range.end.line).toBeLessThanOrEqual(1)
      if (range.end.line === 1) expect(range.end.character).toBeLessThanOrEqual(23)
    }
  })

  test('reports nothing for a well-formed program', async () => {
    const src = '(+ 1 2)'
    expect(await computeDiagnostics(src, computeLineStarts(src))).toEqual([])
  })
})

describe('ScamperLanguageServer diagnostics push', () => {
  function open(text: string) {
    const server = new ScamperLanguageServer()
    const notes: { method?: string; params?: { diagnostics: unknown[] } }[] = []
    server.setSend((m) => {
      notes.push(JSON.parse(m) as { method?: string })
    })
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
    return notes
  }

  const flush = () => new Promise((resolve) => setTimeout(resolve, 20))
  const publishOf = (notes: { method?: string; params?: { diagnostics: unknown[] } }[]) =>
    notes.find((n) => n.method === 'textDocument/publishDiagnostics')

  test('pushes publishDiagnostics with the errors on open', async () => {
    const notes = open('(+ zzz 1)')
    await flush()
    expect(publishOf(notes)?.params?.diagnostics.length).toBeGreaterThan(0)
  })

  test('pushes an empty diagnostic set for clean code', async () => {
    const notes = open('(+ 1 2)')
    await flush()
    expect(publishOf(notes)?.params?.diagnostics).toEqual([])
  })
})

// https://github.com/slag-plt/scamper/issues/43
describe('runtime errors as diagnostics', () => {
  const uri = 'inmemory://main.scm'
  const SRC = '(define f 5)\n(car f)\n(car zzz)'

  /** A document open in the server, and the last diagnostics it published. */
  function open(text = SRC) {
    const server = new ScamperLanguageServer()
    let last: Diagnostic[] = []
    let published = 0
    server.setSend((m) => {
      last = (JSON.parse(m) as { params: { diagnostics: Diagnostic[] } }).params.diagnostics
      published++
    })
    const tell = (method: string, params: unknown) => {
      server.handle(JSON.stringify({ jsonrpc: '2.0', method, params }))
    }
    tell('textDocument/didOpen', {
      textDocument: { uri, languageId: 'scheme', version: 1, text },
    })
    let version = 1
    return {
      server,
      edit: (changed: string) => {
        tell('textDocument/didChange', {
          textDocument: { uri, version: ++version },
          contentChanges: [{ text: changed }],
        })
      },
      messages: async () => {
        await new Promise((resolve) => setTimeout(resolve, 20))
        return last.map((d) => d.message)
      },
      last: () => last,
      published: () => published,
    }
  }

  const carF = mkRange(mkLoc(2, 1, 13), mkLoc(2, 7, 19))
  const mkError = (range = carF, modName?: string, phase: 'Runtime' | 'Parser' = 'Runtime') =>
    new ScamperError(phase, 'expected a pair', modName, range, 'car')
  const UNDEFINED = "Undefined variable 'zzz'"

  test('underlines the code, and says what the output says', async () => {
    const doc = open()
    const e = mkError()
    e.calls = 'in (car 5)'
    doc.server.addRuntimeError(uri, SRC, e)
    expect(await doc.messages()).toEqual([UNDEFINED, 'car: expected a pair\nin (car 5)'])
    expect(doc.last()[1]).toMatchObject({
      severity: 1,
      range: { start: { line: 1, character: 0 }, end: { line: 1, character: 7 } },
    })
  })

  test('only while the program reads as it did when it ran', async () => {
    const doc = open()
    doc.server.addRuntimeError(uri, SRC, mkError())
    doc.edit(`${SRC} `)
    expect(await doc.messages()).toEqual([UNDEFINED])
    // Reported by a run of the code as it was, after the edit.
    doc.server.addRuntimeError(uri, SRC, mkError(mkRange(mkLoc(1, 1, 0), mkLoc(1, 2, 1))))
    expect(await doc.messages()).toEqual([UNDEFINED])
  })

  test('even when the edit that was run has yet to reach the server', async () => {
    const doc = open('(car 1)')
    doc.server.addRuntimeError(uri, SRC, mkError())
    expect(await doc.messages()).toEqual([])
    doc.edit(SRC)
    expect(await doc.messages()).toEqual([UNDEFINED, 'car: expected a pair'])
  })

  test('until they are cleared', async () => {
    const doc = open()
    doc.server.addRuntimeError(uri, SRC, mkError())
    doc.server.clearRuntimeErrors(uri)
    expect(await doc.messages()).toEqual([UNDEFINED])
  })

  test('once for an error that keeps happening', async () => {
    const doc = open()
    doc.server.addRuntimeError(uri, SRC, mkError())
    await doc.messages()
    const before = doc.published()
    for (let i = 0; i < 100; i++) doc.server.addRuntimeError(uri, SRC, mkError())
    expect(await doc.messages()).toEqual([UNDEFINED, 'car: expected a pair'])
    expect(doc.published()).toBe(before)
  })

  test('not where the analysis has already found something', async () => {
    const doc = open()
    const zzz = mkRange(mkLoc(3, 6, 26), mkLoc(3, 8, 28))
    doc.server.addRuntimeError(uri, SRC, mkError(zzz))
    expect(await doc.messages()).toEqual([UNDEFINED])
  })

  test.each([
    ['in another file', mkError(carF, 'm.scm')],
    ['with no place', mkError(noRange)],
    ['of the parser, which the analysis reports', mkError(carF, undefined, 'Parser')],
  ])('not one %s', async (_what, e) => {
    const doc = open()
    doc.server.addRuntimeError(uri, SRC, e)
    expect(await doc.messages()).toEqual([UNDEFINED])
  })
})
