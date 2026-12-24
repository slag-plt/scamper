import { afterEach, describe, expect, test, vi } from 'vitest'
import { hoverAt } from '../../../src/app/web/codemirror/lsp/hover'
import { ScamperLanguageServer } from '../../../src/app/web/codemirror/lsp/server'
import { moduleDocRegistry } from '../../../src/lib'

// The doc registries are built from the library sources on first use (#489).

describe('hoverAt', () => {
  test('renders builtin documentation for the identifier under the cursor', async () => {
    const result = await hoverAt('(car (list 1 2))', 1)
    expect(result).not.toBeNull()
    expect(result?.contents.kind).toBe('markdown')
    expect(result?.contents.value).toContain('car')
    expect(result?.contents.value).toContain('```scheme')
    expect(result?.from).toBe(1)
    expect(result?.to).toBe(4)
  })

  test('returns null when not on a documented identifier', async () => {
    expect(await hoverAt('(car 42)', 6)).toBeNull() // on the number 42
  })

  test('documents a user-defined function from its docstring', async () => {
    const src = [
      ';;; (double x) -> number?',
      ';;;  x : number?',
      ';;; Doubles `x`.',
      '(define double (lambda (x) (* x 2)))',
      '(double 21)',
    ].join('\n')
    const offset = src.lastIndexOf('double') // the call site
    expect((await hoverAt(src, offset))?.contents.value).toContain('Doubles')
  })

  test('documents a user-defined function in a program that does not parse', async () => {
    const src = [
      '(define broken (if',
      ';;; (double x) -> number?',
      ';;;  x : number?',
      ';;; Doubles `x`.',
      '(define double (lambda (x) (* x 2)))',
      '(double',
    ].join('\n')
    expect((await hoverAt(src, src.lastIndexOf('double')))?.contents.value).toContain(
      'Doubles',
    )
  })

  test('documents a qualified reference through its module', async () => {
    const src = '(import image img)\n(img.rgb 1 2 3)'
    const offset = src.indexOf('img.rgb') + 5 // on the `rgb` half
    const result = await hoverAt(src, offset)
    expect(result).not.toBeNull()
    expect(result?.contents.value).toContain('rgb')
    expect(result?.contents.value).toContain('image') // source-module footer
    // The hover span covers the whole dotted identifier.
    expect(src.slice(result?.from, result?.to)).toBe('img.rgb')
  })

  test('a qualified reference through an unknown alias has no hover', async () => {
    const src = '(nope.rgb 1 2 3)'
    expect(await hoverAt(src, src.indexOf('nope.rgb') + 1)).toBeNull()
  })
})

describe('ScamperLanguageServer', () => {
  interface Position {
    line: number
    character: number
  }
  interface Reply {
    id?: number
    result: {
      capabilities?: { hoverProvider?: boolean }
      contents?: { value: string; kind?: string }
      range?: { start: Position; end: Position }
    } | null
    error?: { code: number }
  }

  function drive() {
    const server = new ScamperLanguageServer()
    const sent: string[] = []
    server.setSend((m) => {
      sent.push(m)
    })
    const request = (id: number, method: string, params: unknown) => {
      server.handle(JSON.stringify({ jsonrpc: '2.0', id, method, params }))
    }
    const notify = (method: string, params: unknown) => {
      server.handle(JSON.stringify({ jsonrpc: '2.0', method, params }))
    }
    const reply = (id: number): Promise<Reply> => vi.waitFor(() => {
      const found = sent
        .map((m) => JSON.parse(m) as Reply)
        .find((m) => m.id === id)
      if (found === undefined) {
        throw new Error(`no reply for request ${String(id)}`)
      }
      return found
    })
    return { request, notify, reply }
  }

  test('answers initialize with hover capability and serves a hover request', async () => {
    const { request, notify, reply } = drive()

    request(1, 'initialize', { capabilities: {} })
    expect((await reply(1)).result?.capabilities?.hoverProvider).toBe(true)

    notify('textDocument/didOpen', {
      textDocument: {
        uri: 'inmemory://main.scm',
        languageId: 'scheme',
        version: 1,
        text: '(car (list 1))',
      },
    })
    request(2, 'textDocument/hover', {
      textDocument: { uri: 'inmemory://main.scm' },
      position: { line: 0, character: 1 },
    })

    const hover = (await reply(2)).result
    expect(hover).not.toBeNull()
    expect(hover?.contents?.value).toContain('car')
    expect(hover?.range).toEqual({
      start: { line: 0, character: 1 },
      end: { line: 0, character: 4 },
    })
  })

  test('tracks edits via didChange before answering a hover', async () => {
    const { request, notify, reply } = drive()
    notify('textDocument/didOpen', {
      textDocument: {
        uri: 'inmemory://main.scm',
        languageId: 'scheme',
        version: 1,
        text: '(list 1)',
      },
    })
    notify('textDocument/didChange', {
      textDocument: { uri: 'inmemory://main.scm', version: 2 },
      contentChanges: [{ text: '(car (list 1))' }],
    })
    request(1, 'textDocument/hover', {
      textDocument: { uri: 'inmemory://main.scm' },
      position: { line: 0, character: 2 },
    })
    expect((await reply(1)).result?.contents?.value).toContain('car')
  })

  test('reports method-not-found for unsupported requests', async () => {
    const { request, reply } = drive()
    request(9, 'textDocument/rename', {})
    expect((await reply(9)).error?.code).toBe(-32601)
  })
})

// Hovering the name in an import says what the module is for (#411). No builtin
// These give `rex` a known comment for the duration of a test, then put its
// own back, since the registry is shared by every test in the run.
describe('hovering an import', () => {
  const rexComment = moduleDocRegistry().get('rex')
  afterEach(() => {
    if (rexComment) moduleDocRegistry().set('rex', rexComment)
    else moduleDocRegistry().delete('rex')
  })

  function giveRexAComment(description = 'Patterns for pulling text apart.') {
    moduleDocRegistry().set('rex', { description })
  }

  test("shows the module's comment", async () => {
    giveRexAComment()
    const src = '(import rex)'
    const result = await hoverAt(src, src.indexOf('rex') + 1)
    expect(result).not.toBeNull()
    expect(result?.contents.value).toContain('Patterns for pulling text apart.')
    expect(result?.contents.value).toContain('(import rex)')
    expect(src.slice(result?.from, result?.to)).toBe('rex')
  })

  test('shows it for the aliased form too', async () => {
    giveRexAComment()
    const src = '(import rex r)'
    expect((await hoverAt(src, src.indexOf('rex') + 1))?.contents.value).toContain(
      'Patterns for pulling text apart.',
    )
  })

  test('shows it when hovering the alias', async () => {
    giveRexAComment()
    const src = '(import rex r)'
    expect((await hoverAt(src, src.indexOf(' r)') + 1))?.contents.value).toContain(
      'Patterns for pulling text apart.',
    )
  })

  test('a module with no comment has no hover', async () => {
    // Nothing to say, so nothing is said.
    moduleDocRegistry().delete('rex')
    expect(await hoverAt('(import rex)', 9)).toBeNull()
  })

  test('the module reading is confined to the import', async () => {
    // `rex` used elsewhere is an ordinary name, not the module -- otherwise a
    // module whose name is also a function's would shadow it file-wide.
    giveRexAComment()
    const src = '(import rex)\n(rex-empty)'
    const result = await hoverAt(src, src.indexOf('(rex-empty') + 1)
    expect(result?.contents.value).not.toContain('Patterns for pulling')
    expect(result?.contents.value).toContain('rex-empty')
  })

  test('hovering a function is unaffected', async () => {
    giveRexAComment()
    expect((await hoverAt('(car (list 1 2))', 1))?.contents.value).toContain('car')
  })
})
