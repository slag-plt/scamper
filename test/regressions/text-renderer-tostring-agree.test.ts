import { describe, expect, test } from 'vitest'
import type { Value } from '../../src/lpm'
import { toString } from '../../src/lpm/debug'
import * as U from '../../src/lpm/util'
import TextRenderer from '../../src/lpm/renderers/text'

// #545: the text renderer used to repeat `toString`'s rules by hand, and had no
// `HTMLElement` branch, so the two answered differently for the same value:
// `[HTMLElement]` from one, `[Blob: {}]` from the other. They are one class now
// and cannot drift, so what is left to pin is the answer for an element.
// `test/lpm/util.test.ts` pins the rest.
//
// N.B., this file runs in the suite's default jsdom environment on purpose --
// without a DOM there is no element to ask about. The `typeof` guard outside
// the browser is #514's territory (tostring-without-a-dom.test.ts).
describe('#545: the text renderer and toString name an element', () => {
  const element = () => document.createElement('div')

  // An element reached through each aggregate, since that is how a program
  // meets one: `(display (list (text "hi")))`.
  test.each<[string, Value, string]>([
    ['on its own', element(), '[HTMLElement]'],
    ['in a vector', [element()], '(vector [HTMLElement])'],
    ['in a list', U.mkList(element()), '(list [HTMLElement])'],
    ['in a struct', U.mkStruct('box', ['e'], [element()]), '(box [HTMLElement])'],
    ['in a map', { e: element() }, '{"e" [HTMLElement]}'],
  ])('%s', (_where, v, expected) => {
    expect(TextRenderer.render(v)).toBe(expected)
    expect(toString(v)).toBe(expected)
  })
})
