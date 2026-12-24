import { afterEach, describe, expect, test, vi } from 'vitest'
import { completionsFor } from '../../src/app/web/codemirror/lsp/completion'
import { definitionAt } from '../../src/app/web/codemirror/lsp/definition'
import { documentHighlightsAt } from '../../src/app/web/codemirror/lsp/highlight'
import { hoverAt } from '../../src/app/web/codemirror/lsp/hover'
import { signatureHelpAt } from '../../src/app/web/codemirror/lsp/signature'
import * as fs from '../../src/fs'

// https://github.com/slag-plt/scamper/issues/881
//
// The editor asked every library for a name's documentation before the program,
// and took the oldest meaning of a name instead of the newest.

const DOC = ';;; (circle n) -> number?\n;;;   n : number?\n;;; My own.\n'
const MINE = '(circle n) -> number?'
const LIBRARY = '(circle diameter fill color [line-width] [description]) -> drawing?'

const FILES: Record<string, string> = {
  'mine.scm': '(define-export circle (lambda (n) n))',
  'lab.scm': '(import image)\n(export circle)',
  'hover.scm': '(import image)\n(export circle)',
  'hint.scm': '(import image)\n(export circle)',
}

afterEach(() => { vi.restoreAllMocks() })

function mockFiles(): void {
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in FILES),
    loadFile: (f: string) => Promise.resolve(FILES[f]),
  } as unknown as ReturnType<typeof fs.getFS>)
}

/** The signature that each part of the editor shows for the last call in `src`. */
async function shown(src: string) {
  const start = src.lastIndexOf('(') + 1
  const name = /^[^\s()]+/.exec(src.slice(start))?.[0] ?? ''
  const end = start + name.length
  const items = await completionsFor(src, end)
  return {
    hover: (await hoverAt(src, start))?.contents.value.split('\n')[1],
    hint: (await signatureHelpAt(src, end + 1))?.signatures[0].label,
    suggestion: items.find((item) => item.label === name)?.detail,
  }
}

const everywhere = (signature?: string) =>
  ({ hover: signature, hint: signature, suggestion: signature })

describe('the editor shows the documentation of what a name means there (#881)', () => {
  test("the program's own definition", async () => {
    for (const imports of ['', '(import image)\n']) {
      for (const define of ['define', 'define-export']) {
        const src = `${imports}${DOC}(${define} circle (lambda (n) n))\n(circle 1)`
        expect(await shown(src), src).toEqual(everywhere(MINE))
      }
    }
  })

  test('its own version of a prelude function', async () => {
    const src = `${DOC}(define circle (lambda (n) n))\n(circle 1)`.replaceAll('circle', 'map')
    expect(await shown(src)).toEqual(everywhere('(map n) -> number?'))
  })

  test('nothing, for a name without documentation', async () => {
    for (const src of [
      '(define circle (lambda (n) n))\n(circle 1)',
      `${DOC}(define circle (lambda (n) n))\n(define f (lambda (circle) (circle 1)))`,
      '(let ([circle 1]) (circle 1))',
      '(match 1 [(cons circle _) (circle 1)])',
      '(struct circle (radius))\n(circle 1)',
      '(import tree)\n(struct node (left))\n(node-left 1)',
    ]) {
      expect(await shown(src), src).toEqual(everywhere())
    }
  })

  test('nothing, where a variable, a field or an alias gets its name', async () => {
    for (const src of [
      '(match 1 [(cons circle _) 1])',
      '(define f (lambda (circle) 1))',
      '(struct wheel (circle))',
      '(import "mine.scm" circle)',
    ]) {
      expect(await hoverAt(src, src.indexOf('circle')), src).toBeNull()
    }
  })

  test('the same at either end of a name', async () => {
    const src = '(import image)\n(match 1 [(cons _ circle) circle])'
    const start = src.lastIndexOf('circle')
    for (const offset of [start, start + 'circle'.length]) {
      expect(await hoverAt(src, offset)).toBeNull()
      expect((await definitionAt(src, offset))?.from).toBe(src.indexOf('circle'))
      expect(await documentHighlightsAt(src, offset)).toHaveLength(2)
    }
  })

  test("a struct's, in a pattern with a variable of the same name", async () => {
    const src = '(import tree)\n(match 1 [(node node _ _) node])'
    expect((await hoverAt(src, src.indexOf('node')))?.contents.value).toContain('(node ')
    expect(await hoverAt(src, src.lastIndexOf('node'))).toBeNull()
  })

  test('the hint is for the function that is called, not for a parameter', async () => {
    const src = '(import image)\n(circle (lambda (circle) ))'
    expect((await signatureHelpAt(src, src.length - 2))?.signatures[0].label).toBe(LIBRARY)
  })

  test("a library's, if it is imported", async () => {
    expect(await shown('(import image)\n(circle 1)')).toEqual(everywhere(LIBRARY))
  })

  test('what an imported file defines or passes on', async () => {
    mockFiles()
    expect(await shown('(import "mine.scm")\n(circle 1)')).toEqual(everywhere())
    expect(await shown('(import "lab.scm")\n(circle 1)')).toEqual(everywhere(LIBRARY))
    // The call hint repeats the name as it is written.
    expect(await shown('(import "lab.scm" lab)\n(lab.circle 1)'))
      .toEqual({ ...everywhere(LIBRARY), hint: LIBRARY.replace('circle', 'lab.circle') })
  })
})

test('hover and the hint wait for an imported file (#881)', async () => {
  mockFiles()
  // No other test uses these files, which stay known once they are read.
  const hover = '(import "hover.scm" h)\n(h.circle 1)'
  expect((await hoverAt(hover, hover.lastIndexOf('h.')))?.contents.value).toContain(LIBRARY)
  const hint = '(import "hint.scm" h)\n(h.circle 1)'
  expect((await signatureHelpAt(hint, hint.length - 2))?.signatures[0].label).toContain('h.circle')
})

describe('hovering over a name whose library is not imported', () => {
  const hover = async (src: string) =>
    (await hoverAt(src, src.lastIndexOf('(') + 1))?.contents.value

  test('shows its documentation and the import that is missing', async () => {
    const text = await hover('(circle 1)')
    expect(text).toContain(LIBRARY)
    expect(text).toContain(
      '**Missing import:** add `(import drawing)` or `(import image)` to use this name.')
  })

  test('names only libraries that document it the same way', async () => {
    // lab and reactive have an html? too, with documentation of their own.
    expect(await hover('(html? 1)')).toContain('add `(import image)` to use')
  })

  test('gives the name to write if its library has an alias', async () => {
    const text = await hover('(import image img)\n(circle 1)')
    expect(text).toContain('**Imported as `img`:** write `img.circle` to use this name.')
    expect(text).not.toContain('Missing import')
  })

  test('there is no such note for a name that the program has', async () => {
    for (const src of ['(import image)\n(circle 1)', '(map 1)', `${DOC}(define circle 1)\n(circle 1)`]) {
      expect(await hover(src), src).toBeDefined()
      expect(await hover(src), src).not.toContain('Missing import')
    }
  })
})

test('go to definition finds the newest one (#881)', async () => {
  for (const [src, definition] of [
    ['(define map 1)\n(map 1)', 'map 1)\n'],
    ['(import image)\n(define circle 1)\n(circle 1)', 'circle 1)\n'],
    ['(define a 1)\n(define a 2)\n(a)', 'a 2'],
    ['(struct point (x y))\n(point-y 1)', 'y))'],
    ['(struct point (x y))\n(point? 1)', 'point (x'],
    ['(match 1 [(cons a b) (b)])', 'b)'],
  ]) {
    const span = await definitionAt(src, src.lastIndexOf('(') + 1)
    expect(span?.from, src).toBe(src.indexOf(definition))
  }
})
