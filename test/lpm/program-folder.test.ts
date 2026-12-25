import { LSPClient } from '@codemirror/lsp-client'
import { beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'
import { localBackend, setBackend } from '../../src/fs'
import { NameClashError } from '../../src/fs/fs'
import { useExampleChecks } from '../../src/app/web/composables/use-example-checks'
import { useRepl } from '../../src/app/web/composables/use-repl'
import { useValues } from '../../src/app/web/composables/use-values'
import { transcriptText } from '../../src/app/web/repl-transcript'
import { completionsFor } from '../../src/app/web/codemirror/lsp/completion'
import { computeDiagnostics } from '../../src/app/web/codemirror/lsp/diagnostics'
import { referencesAt } from '../../src/app/web/codemirror/lsp/references'
import { ScamperLanguageServer } from '../../src/app/web/codemirror/lsp/server'
import { createInProcessTransport } from '../../src/app/web/codemirror/lsp/transport'
import { computeLineStarts } from '../../src/app/web/codemirror/lsp/positions'
import { LoggingChannel, mkLoc, mkRange } from '../../src/lpm'
import TextRenderer from '../../src/lpm/renderers/text'
import Scamper, { initialize } from '../../src/scamper'
import { formatSource } from '../../src/scheme/format'
import { MockFileSystem } from '../stubs/mock-file-system'

// #570: a file is looked up beside the file that imports it, and the functions
// that take a file name start from the folder of the program.

let fs: MockFileSystem

beforeAll(async () => {
  await initialize()
})

beforeEach(async () => {
  fs = new MockFileSystem()
  setBackend(localBackend(fs))
  // The same names at the top, which would be found if the folder was lost.
  for (const name of ['helpers.scm', 'data.txt', 'shapes/house.scm', 'shapes/parts.scm']) {
    await fs.saveFile(name, name.endsWith('.scm') ? '(define-export where "the top")' : 'the top')
  }
  await fs.saveFile('labs/data.txt', 'labs')
  await fs.saveFile('labs/helpers.scm', '(define-export where "labs")')
  await fs.saveFile('labs/shapes/parts.scm', '(define-export part "labs/shapes")')
  await fs.saveFile('labs/shapes/data.txt', 'labs/shapes')
  await fs.saveFile('labs/shapes/house.scm', `(import "parts.scm")
    (import file)
    (define-export house (list part (file->string "data.txt")))
    (define-export read (lambda () (file->string "data.txt")))`)
})

/** @returns what `src` outputs as a program in `folder` */
async function run(src: string, folder = 'labs'): Promise<unknown[]> {
  const out = new LoggingChannel()
  const request = await Scamper.getInstance().execute({ src, folder, out, err: out })
  await request?.done
  return out.log
}

describe('an import', () => {
  test('is of the file beside the program', async () => {
    expect(await run('(import "helpers.scm")\nwhere')).toEqual(['"labs"'])
    expect(await run('(import "helpers.scm")\nwhere', '')).toEqual(['"the top"'])
  })

  test('in an imported file is of the one beside that', async () => {
    expect(await run('(import "shapes/house.scm" h)\n(car h.house)')).toEqual(['"labs/shapes"'])
  })

  test('of a file loads it once, however it is written', async () => {
    await fs.saveFile('labs/box.scm', '(define-export box (vector 0))')
    await fs.saveFile('labs/set.scm', '(import "./box.scm")\n(vector-set! box 0 1)')
    expect(await run('(import "set.scm")\n(import "shapes/../box.scm")\nbox')).toEqual(['(vector 1)'])
  })

  test('that fails names the file with its folder', async () => {
    await fs.saveFile('labs/bad.scm', '(import "gone.scm")')
    expect(await run('(import "bad.scm")')).toEqual([
      'Runtime error: Attempted to import file "labs/gone.scm" but it does not exist!',
    ])
  })

  test.each(['../helpers.scm', '/helpers.scm'])('of %s is an error', async (name) => {
    const message = `Cannot import "${name}": it is outside of this file's folder`
    expect(await run(`(import "${name}")\n(display 1)`)).toEqual([
      expect.stringContaining(message) as string,
    ])
    const src = `(import "${name}")\nwhere`
    const found = await computeDiagnostics(src, computeLineStarts(src), 'labs')
    expect(found.map((d) => d.message)).toEqual([message])
  })

  test('in a file in another folder cannot leave that one', async () => {
    await fs.saveFile('labs/shapes/up.scm', '(import "../helpers.scm")')
    expect(await run('(import "shapes/up.scm")')).toEqual([
      'Parser error [labs/shapes/up.scm 1:9-1:24]: Cannot import "../helpers.scm": ' +
        "it is outside of this file's folder",
    ])
  })

  test('is still as it was written after formatting', () => {
    const src = '(import "./shapes/../helpers.scm")\n'
    expect(formatSource(src)).toContain(src.trim())
  })
})

describe('a function that takes a file name', () => {
  test('starts from the folder of the program', async () => {
    expect(await run('(import file)\n(file->string "data.txt")')).toEqual(['"labs"'])
    expect(await run('(with-file "data.txt" (lambda (s) s))')).toEqual(['"labs"'])
    expect(await run('(import file)\n(file-exists? "shapes/data.txt")\n(file-exists? "shapes")'))
      .toEqual(['#t', '#f'])
  })

  test('does so in an imported file too, as it loads and later', async () => {
    expect(await run('(import "shapes/house.scm")\nhouse\n(read)')).toEqual([
      '(list "labs/shapes" "labs")',
      '"labs"',
    ])
  })

  test('writes there', async () => {
    await run('(import file)\n(string->file "hi" "notes/hello.txt")\n(lines->file (list "a") "b.txt")')
    expect(await fs.loadFile('labs/notes/hello.txt')).toBe('hi')
    expect(await fs.loadFile('labs/b.txt')).toBe('a\n')
  })

  test('says so if there is a folder of that name', async () => {
    vi.spyOn(fs, 'saveBytes').mockRejectedValue(new NameClashError('There is a folder called labs/shapes'))
    expect(await run('(import file)\n(string->file "x" "shapes")')).toEqual([
      expect.stringContaining(
        'Could not write to the file "shapes": There is a folder called labs/shapes'),
    ])
  })

  test('cannot go out of it', async () => {
    const [error] = await run('(import file)\n(string->file "hi" "../data.txt")')
    expect(error).toContain('Cannot access "../data.txt": the file is outside of the program\'s folder')
    expect(await fs.loadFile('data.txt')).toBe('the top')
    expect(await run('(import file)\n(with-handler (lambda (e) "caught") (lambda () (file->string "../data.txt")))'))
      .toEqual(['"caught"'])
  })

  test('says what the program called the file', async () => {
    const [error] = await run('(import file)\n(file->string "gone.txt")')
    expect(error).toContain('File "gone.txt" does not exist')
  })

  test.each(['', '.', 'shapes/..'])('finds no file called "%s"', async (name) => {
    for (const folder of ['', 'labs']) {
      expect(await run(`(import file)\n(file-exists? "${name}")`, folder)).toEqual(['#f'])
      expect(await run(`(import file)\n(file->string "${name}")`, folder))
        .toEqual([expect.stringContaining(`File "${name}" does not exist`)])
    }
  })

  test('stays there in a program that continues another one', async () => {
    const out = new LoggingChannel()
    const first = await Scamper.getInstance().execute({ src: '(import file)', folder: 'labs', out, err: out })
    const next = await Scamper.getInstance().executeEmbedded({
      src: '(import "shapes/parts.scm")\n(list part (file->string "data.txt"))',
      env: await first?.done,
      out,
      err: out,
    })
    await next?.done
    expect(out.log).toEqual(['(list "labs/shapes" "labs")'])
  })

  test('starts from its own program while another one runs', async () => {
    const src = '(import file)\n(file->string "data.txt")\n(file->string "data.txt")'
    const out = new LoggingChannel()
    const embedded = await Scamper.getInstance().executeEmbedded({ src, out, err: out })
    const [inLabs] = await Promise.all([run(src), embedded?.done])
    expect(inLabs).toEqual(['"labs"', '"labs"'])
    expect(out.log).toEqual(['"the top"', '"the top"'])
  })
})

// Whether it reads the file itself, or an imported file does so as it loads.
const READS = `(import "helpers.scm")
(import file)
(import "shapes/house.scm")
(list where (file->string "data.txt") house)`
const ALL_READ = '(list "labs" "labs" (list "labs/shapes" "labs"))'

describe('the folder also counts', () => {
  test('in a trace', async () => {
    const trace = await Scamper.getInstance().traceStatement({
      src: READS,
      folder: 'labs',
      cursorLoc: mkLoc(4, 1, READS.lastIndexOf('(list')),
      err: new LoggingChannel(),
    })
    expect(trace?.steps.map((s) => TextRenderer.render(s)).at(-1)).toContain(ALL_READ)
  })

  test('in the REPL, and in a trace of what was typed there', async () => {
    const repl = useRepl()
    await repl.open('labs/lab1.scm', '(import "helpers.scm")\n(import file)')
    expect(repl.folder.value).toBe('labs')
    await repl.submit('(list where (file->string "data.txt"))')
    await repl.submit('(import "shapes/house.scm")')
    await repl.submit('(car house)')
    const text = transcriptText(repl.entries.value)
    expect(text).toContain('(list "labs" "labs")')
    expect(text).toContain('"labs/shapes"')

    const entry = repl.entries.value.find((e) => e.source.startsWith('(list where'))
    const trace = await Scamper.getInstance().traceReplEntry({
      src: '(file->string "data.txt")',
      // eslint-disable-next-line @typescript-eslint/no-non-null-assertion
      env: entry!.env!,
      err: new LoggingChannel(),
    })
    expect(trace?.steps.map((s) => TextRenderer.render(s)).at(-1)).toContain('"labs"')

    await fs.saveFile('labs/only-here.scm', '(define-export x 1)')
    const importing = await Scamper.getInstance().traceReplEntry({
      src: '(import "only-here.scm")',
      // eslint-disable-next-line @typescript-eslint/no-non-null-assertion
      env: entry!.env!,
      err: new LoggingChannel(),
    })
    expect(importing?.steps.map((s) => TextRenderer.render(s)).join()).not.toContain('not exist')
    repl.close()
  })

  const DOCUMENTED = `(import "helpers.scm")
(import file)
(import "shapes/house.scm")
;;; (places) -> list?
;;; Where the files are.
;;; @example (places) -> (list "labs" "labs" (list "labs/shapes" "labs"))
(define places (lambda () (list where (file->string "data.txt") house)))`

  test('in an example', async () => {
    const checks = useExampleChecks()
    await checks.runChecks(DOCUMENTED, 'labs')
    expect(checks.outcomes.value.map((o) => o.status)).toEqual(['pass'])
  })

  test('in the Values panel', async () => {
    const values = useValues()
    const expression = '(list where (file->string "data.txt") house)'
    const at = DOCUMENTED.lastIndexOf(expression)
    const loc = (idx: number) => mkLoc(7, 1, idx)
    await values.take(
      DOCUMENTED, mkRange(loc(at), loc(at + expression.length - 1)), 'labs')
    const shown = values.snapshot.value
    const rows = shown?.kind === 'values' ? shown.rows : []
    expect(rows.map((r) => TextRenderer.render(r.value))).toEqual([ALL_READ])
  })

  test('in the editor', async () => {
    const src = '(import "shapes/parts.scm")\npart\npart'
    expect(await computeDiagnostics(src, computeLineStarts(src), 'labs')).toEqual([])
    expect((await computeDiagnostics(src, computeLineStarts(src))).map((d) => d.message))
      .toContain("Undefined variable 'part'")
    expect((await completionsFor(src, src.length, undefined, 'labs')).map((c) => c.label))
      .toContain('part')
    expect(await referencesAt(src, src.length - 1, 'labs')).toHaveLength(2)
  })

  test('in the editor, for what an imported file imports', async () => {
    await fs.saveFile('labs/shapes/all.scm', '(import "parts.scm")\n(export part)')
    const src = '(import "shapes/all.scm")\npart'
    expect(await computeDiagnostics(src, computeLineStarts(src), 'labs')).toEqual([])
  })

  test('for everything that the editor asks the language server', async () => {
    await fs.saveFile('labs/own.scm', '(define-export map 1)\n(define-export part 2)')
    const server = new ScamperLanguageServer()
    const client = new LSPClient().connect(createInProcessTransport(server))
    await client.initializing
    const uri = 'inmemory://main.scm'
    const text = '(import "own.scm")\n(map 1)'
    const at = { textDocument: { uri }, position: { line: 1, character: 2 } }
    const ask = (method: string) => client.request<unknown, unknown>(`textDocument/${method}`, at)

    client.notification('textDocument/didOpen', {
      textDocument: { uri, languageId: 'scheme', version: 1, text },
    })
    // At the top there is no `own.scm`, so this is the `map` of the prelude.
    expect(JSON.stringify(await ask('hover'))).toContain('map')
    server.setFolder(uri, 'labs')
    for (const version of [2, 3]) {
      expect(await ask('hover')).toBeNull()
      expect(JSON.stringify(await ask('completion'))).toContain('"part"')
      client.notification('textDocument/didChange', {
        textDocument: { uri, version }, contentChanges: [{ text }],
      })
    }
  })

  test('in the editor of a file that moves to another folder', async () => {
    const sent: string[] = []
    const server = new ScamperLanguageServer()
    server.setSend((message) => { sent.push(message) })
    const uri = 'inmemory://main.scm'
    server.handle(JSON.stringify({
      jsonrpc: '2.0',
      method: 'textDocument/didOpen',
      params: { textDocument: { uri, languageId: 'scheme', version: 1, text: '(import "shapes/parts.scm")\npart' } },
    }))
    await expect.poll(() => sent.at(-1)).toContain("Undefined variable 'part'")
    server.setFolder(uri, 'labs')
    await expect.poll(() => sent.at(-1)).toContain('"diagnostics":[]')
  })
})
