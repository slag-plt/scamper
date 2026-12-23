import { mount } from '@vue/test-utils'
import { describe, expect, test } from 'vitest'
import { transcriptText } from '../../src/app/web/repl-transcript'
import type { Value } from '../../src/lpm'
import HtmlRenderer from '../../src/lpm/renderers/html'
import MessageRenderer from '../../src/lpm/renderers/message'
import TextRenderer from '../../src/lpm/renderers/text'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import { mkList, mkPair, mkStruct, vectorToList } from '../../src/lpm/util'
import { initialize } from '../../src/scamper'
import { runProgram, runProgramTraced } from '../harness.js'

await initialize()

// https://github.com/slag-plt/scamper/issues/812
//
// `vector-set!` and `ref-set!` can put a value inside itself. Every renderer
// but the one for messages then recurred until the stack ran out. The program
// stopped with a RangeError that named no line, and in the IDE the output pane
// broke: it showed nothing for the value, no error, and nothing after it.
//
// None of these can hang: without a check, a renderer runs out of stack in well
// under a second.

/** The text each renderer that lays a value out in full gives for `v`. */
const surfaces: [name: string, render: (v: Value) => string | null][] = [
  ['text', (v) => TextRenderer.render(v)],
  ['the IDE', (v) => vueText(v)],
  ['an embedded reading', (v) => HtmlRenderer.render(v).textContent],
]

const vueText = (value: Value): string | null =>
  (mount(ValueRenderer, { props: { value } }).element as HTMLElement)
    .textContent

/** Each kind of value that can hold another, holding itself. */
function cyclicValues(): [name: string, v: Value, shown: string][] {
  const vector: Value[] = [1, 2, 3]
  vector[1] = vector
  const ref = mkStruct('ref', ['value'], [0])
  ref.value = ref
  const map: Record<string, Value> = {}
  map.self = map
  // A list and a pair cannot be changed, so the way back is through a vector.
  const inList: Value[] = [0]
  const list = mkList(1, inList)
  inList[0] = list
  const inPair: Value[] = [0]
  const pair = mkPair(1, inPair)
  inPair[0] = pair
  // Two ways back: with only a depth limit, each level would double the output.
  const twice: Value[] = []
  twice.push(twice, twice)
  return [
    ['a vector', vector, '(vector 1 [circular] 3)'],
    ['a ref', ref, '(ref [circular])'],
    ['a map', map, '{"self" [circular]}'],
    ['a list', list, '(list 1 (vector [circular]))'],
    ['a pair', pair, '(pair 1 (vector [circular]))'],
    ['a vector, twice', twice, '(vector [circular] [circular])'],
  ]
}

describe.each(surfaces)('#812: %s shows where a value holds itself', (_, render) => {
  test.each(cyclicValues())('%s', (_name, v, shown) => {
    expect(render(v)).toBe(shown)
  })
})

describe('#812: a program that displays such a value', () => {
  const PROGRAM = `(define r (ref 0))
(ignore (ref-set! r r))
(display r)
(display "after")`

  test('shows it, and keeps running', async () => {
    expect(await runProgram(PROGRAM)).toEqual([
      'void',
      '(ref [circular])',
      '"after"',
    ])
  })

  test('can be traced', async () => {
    expect((await runProgramTraced(PROGRAM)).slice(-2)).toEqual([
      '--> (ref [circular])',
      '--> "after"',
    ])
  })

  test('names it in an error in the same way', async () => {
    expect(
      await runProgram('(define r (ref 0))\n(ignore (ref-set! r r))\n(r 1)'),
    ).toEqual([
      'void',
      'Runtime error [3:1-3:5]: Not a function or closure: (ref [circular])',
    ])
  })

  test('can be copied from the transcript', () => {
    const v: Value[] = []
    v.push(v)
    expect(transcriptText([{ source: 'v', values: [v] }])).toBe(
      'v\n(vector [circular])',
    )
  })
})

// What the check must leave alone: it is about a value *inside itself*, not one
// that is large, deep, or met twice.
describe.each(surfaces)('#812: %s still shows every other value in full', (_, render) => {
  test('one value in two places', () => {
    const shared: Value[] = [1]
    expect(render([shared, mkList(shared), shared])).toBe(
      '(vector (vector 1) (list (vector 1)) (vector 1))',
    )
  })

  test('lists that share a tail', () => {
    const tail = mkList(2, 3)
    expect(render([tail, mkStruct('box', ['v'], [tail])])).toBe(
      '(vector (list 2 3) (box (list 2 3)))',
    )
  })

  test('the same atom at every level', () => {
    expect(render([1, [1, [1]]])).toBe('(vector 1 (vector 1 (vector 1)))')
  })

  test('a deep value', () => {
    const depth = 500
    let v: Value = 0
    for (let i = 0; i < depth; i++) v = [v]
    expect(render(v)).toBe(`${'(vector '.repeat(depth)}0${')'.repeat(depth)}`)
  })
})

test('#812: a long list still prints in full', () => {
  const n = 100_000
  const text = TextRenderer.render(vectorToList(new Array<Value>(n).fill(7)))
  expect(text).toHaveLength('(list)'.length + 2 * n)
})

test('#812: a message about a value in two places shows it twice', () => {
  const shared: Value[] = [1]
  expect(MessageRenderer.render([shared, shared])).toBe(
    '(vector (vector 1) (vector 1))',
  )
})
