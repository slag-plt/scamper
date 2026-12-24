import { afterEach, expect, test } from 'vitest'
import '../../src/app/web/renderers'
import type { Value } from '../../src/lpm'
import { drawValue } from '../../src/lpm/renderers/draw'
import * as U from '../../src/lpm/util'
import { byId, required } from '../dom'

// Where a box-and-pointer drawing puts things, which only a browser works out:
// each arrow starts at its box and ends at its value, and nothing is covered.

afterEach(() => { document.body.replaceChildren() })

const show = (v: Value) => {
  document.body.append(drawValue(v, undefined, '7'))
}

const rect = (el: Element) => el.getBoundingClientRect()

/** The arrow from each box of `row` and the value it points to, in order. */
function arrows(row: Element) {
  const stems = [...row.querySelectorAll(':scope > .scamper-arrow-stem')]
  return stems.map((stem) => ({
    stem: rect(stem),
    value: rect(required(stem.nextElementSibling, 'a value')),
  }))
}

const rowOf = (id: string) => required(byId(id).closest('.scamper-box-row'), 'a row')

test.each<[string, Value, string[]]>([
  ['a list', U.mkList(1, U.mkList(2, 3), 'four'), ['0', '1', '2']],
  ['a vector', [1, [2, 3, 4], 'five', U.mkPair(6, 7)], ['0', '1', '2', '3']],
  ['a pair', U.mkPair([1, 2], U.mkPair(3, 4)), ['0', '1']],
])('in %s, every arrow joins its box to its value', (_kind, v, indices) => {
  show(v)
  const drawn = arrows(rowOf('7:0:0 val'))
  expect(drawn).toHaveLength(indices.length)
  drawn.forEach(({ stem, value }, i) => {
    const box = rect(byId(`7:0:${indices[i]} val`))
    expect(stem.top).toBeCloseTo(box.bottom, 0)
    expect(stem.left + stem.width / 2).toBeCloseTo(box.left + box.width / 2, 0)
    expect(stem.height).toBeGreaterThanOrEqual(20)
    expect(stem.bottom).toBeCloseTo(value.top, 0)
    // A value is above those to its left, so it is out of their arrows' way.
    for (const other of drawn.slice(0, i)) {
      expect(other.value.top).toBeGreaterThanOrEqual(value.bottom)
      expect(other.stem.right).toBeLessThanOrEqual(value.left)
    }
  })
})

test('the fields of a struct are apart, each beside its value', () => {
  show(U.mkStruct('node', ['left', 'right'], [U.mkList(1, 2, 3), 5]))
  const left = rect(byId('7:0:0 val'))
  const right = rect(byId('7:0:1 val'))
  const list = rect(rowOf('7:0:0:0 val'))
  expect(left.right).toBe(right.right)
  expect(list.left).toBeGreaterThan(left.right)
  expect(list.top).toBeCloseTo(left.top, 0)
  expect(right.top).toBeGreaterThanOrEqual(list.bottom)
})

test('a struct with no fields is as wide as its name', () => {
  show(U.mkStruct('leaf', [], []))
  expect(rect(byId('7:0:0 val')).width).toBeLessThan(100)
})

test('a very deep value does not crash the page', () => {
  let v: Value = null
  for (let i = 0; i < 2000; i++) v = [v]
  show(v)
  expect(rect(document.body.children[0]).height).toBeGreaterThan(100)
})

test('a drawing takes up the room that it fills', () => {
  // The height was once worked out by hand, and what came next ran into it.
  show(U.mkList(U.mkList(1, 2), [3, U.mkList(4)], 5))
  show(6)
  const [drawing, next] = [...document.body.children].map(rect)
  for (const el of document.body.children[0].querySelectorAll('*')) {
    expect(rect(el).bottom).toBeLessThanOrEqual(drawing.bottom + 1)
  }
  expect(next.top).toBeGreaterThanOrEqual(drawing.bottom)
})
