import { afterEach, describe, expect, test, vi } from 'vitest'
import { test_testResultOk } from '../../src/js/test/index.js'
import { noRange, ReportError, type Value } from '../../src/lpm/index.js'
import MessageRenderer from '../../src/lpm/renderers/message.js'
import TextRenderer from '../../src/lpm/renderers/text.js'
import * as U from '../../src/lpm/util.js'
import { runProgram } from '../harness.js'

describe('MessageRenderer', () => {
  test.each<[string, Value]>([
    ['a number', 5],
    ['void', undefined],
    ['a string with a line break', 'a\nb'],
    ['a nested list', U.mkList(1, U.mkList(2, U.mkPair(3, null)))],
    ['a map', { a: [1, 2] }],
  ])('writes %s in full, as the text renderer does', (_what, v) => {
    expect(MessageRenderer.render(v)).toBe(TextRenderer.render(v))
  })

  test('names an object that no code writes, rather than print its insides', () => {
    class Own { x = 1 }
    expect(MessageRenderer.render(U.mkList(new Event('click'), new Float32Array(2), new Own())))
      .toBe('(list [Event] [Float32Array] [Object])')
  })

  test("does not take the text renderer's custom renderers", () => {
    expect(MessageRenderer.render(U.mkList(test_testResultOk('adds'))))
      .toBe('(list (test-result-ok "adds"))')
  })

  test('takes custom renderers of its own, for a nested value too', () => {
    MessageRenderer.registerCustomRenderer(
      (v) => U.isStructKind(v, 'picture'),
      () => '[picture]',
    )
    expect(MessageRenderer.render(U.mkList(U.mkStruct('picture', ['w'], [9]))))
      .toBe('(list [picture])')
  })

  test('cuts a value short after 200 characters, and no sooner', () => {
    // The quotes around a string are two of the characters.
    expect(MessageRenderer.render('x'.repeat(198))).toBe(`"${'x'.repeat(198)}"`)
    expect(MessageRenderer.render('x'.repeat(199))).toBe(`"${'x'.repeat(199)}…`)
  })

  test('shows the start of a long value exactly', () => {
    // Digits write the least of any value, so the most of them have to show.
    const v = U.mkList(...Array.from({ length: 300 }, (_, i) => i % 10))
    expect(MessageRenderer.render(v))
      .toBe(`${TextRenderer.render(v).slice(0, 200)}…`)
  })

  test('shows more, or less, where asked to', () => {
    expect(MessageRenderer.renderUpTo(5, U.mkList(1, 2, 3))).toBe('(list…')
    expect(MessageRenderer.renderUpTo(300, 'x'.repeat(298)))
      .toBe(`"${'x'.repeat(298)}"`)
  })

  test('shows the start of a long string exactly, with a lot to escape', () => {
    const text = MessageRenderer.render(U.mkList('\n'.repeat(1e6), 1))
    expect(text).toBe(`${`(list "${'\\n'.repeat(100)}`.slice(0, 200)}…`)
  })

  test('copes with a value that contains itself, even twice', () => {
    const v: Value[] = []
    v.push(v, v)
    expect(MessageRenderer.render(v)).toBe('(vector [circular] [circular])')
  })
})

// An import cycle here would crash the page or not, depending on which module
// happened to load first.
describe('the renderer loads, whichever of these comes first', () => {
  afterEach(() => { vi.resetModules() })

  test.each([
    ['error', () => import('../../src/lpm/error.js')],
    ['lang', () => import('../../src/lpm/lang.js')],
    ['util', () => import('../../src/lpm/util.js')],
    ['report-error', () => import('../../src/lpm/report-error.js')],
    ['renderers/index', () => import('../../src/lpm/renderers/index.js')],
    ['renderers/text', () => import('../../src/lpm/renderers/text.js')],
    ['renderers/message', () => import('../../src/lpm/renderers/message.js')],
  ])('%s', async (_name, load) => {
    vi.resetModules()
    await load()
    const fresh = await import('../../src/lpm/renderers/message.js')
    expect(fresh.default.render(5)).toBe('5')
  })
})

describe('the messages that show a value use it', () => {
  test.each([
    ['a procedure call', '("a\\nb" 1)', 'Not a function or closure: "a\\nb"'],
    ['assoc-ref', '(assoc-ref "a\\nb" null)', 'key "a\\nb" not found'],
    ['hash-ref', '(hash-ref {} "a\\nb")', 'no value for key "a\\nb"'],
    ['digit-value', '(digit-value #\\newline)', '#\\newline is not a decimal digit'],
    ['a colour name', '(color-name->rgb "a\\nb")', 'unknown color name "a\\nb"'],
    ['a sample', '(sample-node (vector "a"))', '1.0, received "a"'],
    ['a void sample', '(sample-node (vector void))', '1.0, received void'],
    ['a plot option', '(with-plot-options (list (pair "a\\nb" 1)) (plot-linear))', 'plot option provided: "a\\nb"'],
    ['a file name', '(image-load "a\\nb")', 'Cannot load "a\\nb" as an image'],
  ])('%s', async (_what, code, message) => {
    const out = await runProgram(`(import audio)\n(import data)\n(import file)\n(import image)\n${code}`)
    expect(out).toEqual([expect.stringContaining(message)])
  })

  test('a reported value', () => {
    expect(new ReportError('x'.repeat(300), noRange).message)
      .toBe(`Reported value: "${'x'.repeat(199)}…`)
  })
})

test('calling a value that contains itself reports it, and where', async () => {
  const out = await runProgram('(define r (ref 0))\n(ignore (ref-set! r r))\n(r 1)')
  expect(out).toEqual([
    'void',
    'Runtime error [3:1-3:5]: Not a function or closure: (ref [circular])',
  ])
})
