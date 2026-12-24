import { describe, expect, test } from 'vitest'
import { transcriptText } from '../../../src/app/web/repl-transcript'
import { drawing_rectangle } from '../../../src/js/image/drawing'
import type { Value } from '../../../src/lpm'
import { ScamperError } from '../../../src/lpm/error'
import TextRenderer from '../../../src/lpm/renderers/text'
import { mkStruct } from '../../../src/lpm/util'

// What the Copy button hands to the clipboard (#459): the transcript as plain
// text, shaped like what a drag across the entries copies. Not identical to it
// -- see the drawing case below, which a drag gets nothing at all for.
// Nothing here mounts anything -- the entries are plain objects, since that is
// all the function asks for.
describe('the REPL transcript as text', () => {
  test('what was typed and what it printed alternate, in order', () => {
    expect(
      transcriptText([
        { source: '(+ 1 2)', values: [3] },
        { source: '(define x 5)', values: [] },
        { source: '(list x x)', values: ['first', 'second'] },
      ]),
    ).toBe('(+ 1 2)\n3\n(define x 5)\n(list x x)\n"first"\n"second"')
  })

  test('an entry that printed nothing contributes only what was typed', () => {
    expect(transcriptText([{ source: '(define x 5)', values: [] }])).toBe(
      '(define x 5)',
    )
  })

  test('output from something the file left running contributes only itself', () => {
    // use-repl gives such output an entry of its own with no source, and the
    // window shows no prompt above it either.
    expect(transcriptText([{ source: '', values: ['tick'] }])).toBe('"tick"')
  })

  test('an error is copied as it was read', () => {
    expect(
      transcriptText([
        {
          source: '(/ 1 0)',
          values: [new ScamperError('Runtime', 'division by zero')],
        },
      ]),
    ).toBe('(/ 1 0)\nRuntime error: division by zero')
  })

  test('a drawing is copied as the expression that makes it', () => {
    const text = transcriptText([
      {
        source: '(rectangle 20 10 "solid" "red")',
        values: [drawing_rectangle(20, 10, 'solid', 'red')],
      },
    ])
    expect(text.split('\n')[1]).toBe('(rectangle 20 10 "solid" (rgb 255 0 0 255))')
  })

  test('a value far too large to copy is cut short', () => {
    // Every pixel of a photo, say, is tens of megabytes of string.
    const pixels = new Array<number>(20_000).fill(0.5)
    const printed = transcriptText([
      { source: '(pixels photo)', values: [pixels] },
    ]).replace('(pixels photo)\n', '')
    expect(printed.length).toBeLessThan(25_000)
    expect(printed.endsWith('...')).toBe(true)
  })

  test('but not one that is long only for its indentation', () => {
    const tree = (depth: number): Value =>
      depth === 0
        ? null
        : mkStruct('node', ['v', 'l', 'r'], [depth, tree(depth - 1), tree(depth - 1)])
    const printed = transcriptText([{ source: '', values: [tree(8)] }])
    const code = TextRenderer.render(tree(8))
    expect(printed.length).toBeGreaterThan(2 * code.length)
    expect(printed.replace(/\n */g, ' ')).toBe(code)
  })

  test('nothing run yet is nothing to copy', () => {
    expect(transcriptText([])).toBe('')
  })
})
