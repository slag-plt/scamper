import { mount } from '@vue/test-utils'
import { expect, test } from 'vitest'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import ValuesWindow from '../../src/app/web/components/ValuesWindow.vue'
import { noRange } from '../../src/lpm'
import { mkCons } from '../../src/lpm/util'
import type { Value } from '../../src/lpm/lang'

// https://github.com/slag-plt/scamper/issues/444
//
// ValueRenderer declared its prop from the type `Value`, a union that includes
// `boolean`, so Vue's compiler put `Boolean` in the prop's runtime type. That
// switches on Vue's HTML boolean-attribute casting, which turns an incoming
// `''` -- or the prop's own name, `"value"` -- into `true`, so the empty string
// reached the renderer already a boolean and printed as `#t`. The renderer
// itself was never wrong: it picks the string strategy for `''` and the text
// and CLI renderers print it correctly, which is why only the IDE showed this.

/** What the Values panel draws for an expression whose one value is `value`. */
function drawnInValuesPanel(value: Value): string {
  return mount(ValuesWindow, {
    props: {
      isStale: false,
      snapshot: {
        kind: 'values',
        expression: 'x',
        range: noRange,
        examples: [],
        example: 0,
        params: [],
        rows: [{ args: [], finished: true, value }],
        started: true,
        end: { tag: 'finished' },
      },
    },
  })
    .get('td')
    .text()
}

test('the empty string renders as "" rather than #t (#444)', () => {
  expect(mount(ValueRenderer, { props: { value: '' } }).text()).toBe('""')
  expect(drawnInValuesPanel('')).toBe('""')
})

// The other half of Vue's casting rule: a value equal to the prop's own
// hyphenated name was cast to `true` too, so this string was never empty and
// still printed as #t.
test('a string equal to the prop\'s name renders as itself (#444)', () => {
  expect(mount(ValueRenderer, { props: { value: 'value' } }).text()).toBe(
    '"value"',
  )
  expect(drawnInValuesPanel('value')).toBe('"value"')
})

test('an empty string inside a list renders as "" (#444)', () => {
  const list = mkCons('a', mkCons('', mkCons('b', null)))
  expect(mount(ValueRenderer, { props: { value: list } }).text()).toBe(
    '(list"a""""b")',
  )
})

test('other values are unaffected (#444)', () => {
  const cases: [Value, string][] = [
    ['hi', '"hi"'],
    [true, '#t'],
    [false, '#f'],
    [0, '0'],
    [null, 'null'],
    // Void draws as a hidden element, so it contributes no text at all (#596).
    [undefined, ''],
  ]
  for (const [value, expected] of cases) {
    expect(mount(ValueRenderer, { props: { value } }).text()).toBe(expected)
  }
})

test('the Values panel names void, which otherwise draws as nothing', () => {
  expect(drawnInValuesPanel(undefined)).toBe('void')
})
