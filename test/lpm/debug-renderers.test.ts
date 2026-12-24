import { mount } from '@vue/test-utils'
import { describe, expect, test } from 'vitest'
import { ref } from 'vue'
import '../../src/app/web/renderers'
import { drawing_circle } from '../../src/js/image/drawing'
import type { Value } from '../../src/lpm'
import HtmlRenderer from '../../src/lpm/renderers/html'
import TextRenderer from '../../src/lpm/renderers/text'
import { RenderOptionsKey } from '../../src/lpm/renderers/vue/render-options'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import * as U from '../../src/lpm/util'

// The `debug` category (#779): lists, pairs, vectors and structs as boxes and
// pointers. How a drawing itself looks and is read is in draw.test.ts.

function inIde(value: Value): Element {
  const host = document.createElement('div')
  mount(ValueRenderer, {
    props: { value },
    global: {
      provide: { [RenderOptionsKey as symbol]: ref({ category: 'debug' }) },
    },
    attachTo: host,
  })
  return host
}

function inPage(value: Value): Element {
  const host = document.createElement('div')
  host.append(HtmlRenderer.render(value, { category: 'debug' }))
  return host
}

describe.each([
  ['in the IDE', inIde],
  ['in a page', inPage],
])('debug, %s', (_where, show) => {
  test.each<[string, Value, string]>([
    ['a list', U.mkList(1, 2), '.scamper-list-row'],
    ['null', null, '.scamper-null-box'],
    ['a pair', U.mkPair(1, 2), '.scamper-pair-row'],
    ['a vector', [1, 2], '.scamper-vector-row'],
    ['a struct', U.mkStruct('point', ['x'], [1]), '.scamper-struct-fields'],
  ])('%s is drawn as boxes', (_what, value, selector) => {
    expect(show(value).querySelectorAll(selector)).toHaveLength(1)
  })

  test('a list in a map is drawn as boxes too', () => {
    expect(show({ a: U.mkList(1) }).querySelector('.scamper-list-row')).not.toBeNull()
  })

  test('a map and a vector that hold each other end', () => {
    const map: Record<string, Value> = {}
    map.a = [map]
    expect(show(map).textContent).toContain('[circular]')
  })

  test('an image is still a picture', () => {
    const shown = show(drawing_circle(20, 'solid', 'red'))
    expect(shown.querySelectorAll('canvas')).toHaveLength(1)
    expect(shown.querySelector('.scamper-struct-fields')).toBeNull()
  })

  test('what is in a box, and is not one, is shown as it always is', () => {
    const shown = show([drawing_circle(20, 'solid', 'red'), { a: U.mkList(1) }])
    const [image, map] = shown.querySelectorAll('.scamper-vector-row > .scamper-val-box')
    expect(image.querySelectorAll('canvas')).toHaveLength(1)
    expect(map.textContent).toContain('"a"')
    expect(map.querySelector('.scamper-list-row')).not.toBeNull()
  })

  test('a number is as usual', () => {
    expect(show(5).textContent).toBe('5')
  })
})

test('in the IDE, a drawing follows its value and leaves nothing behind', async () => {
  const host = document.createElement('div')
  const wrapper = mount(ValueRenderer, {
    props: { value: [drawing_circle(20, 'solid', 'red')] },
    global: {
      provide: { [RenderOptionsKey as symbol]: ref({ category: 'debug' }) },
    },
    attachTo: host,
  })
  expect(host.querySelectorAll('canvas')).toHaveLength(1)
  await wrapper.setProps({ value: U.mkList(drawing_circle(20, 'solid', 'red'), 2) })
  expect(host.querySelectorAll('canvas')).toHaveLength(1)
  expect(host.querySelector('.scamper-vector-row')).toBeNull()
  expect(host.querySelectorAll('.scamper-list-row')).toHaveLength(1)
  wrapper.unmount()
  expect(host.textContent).toBe('')
  expect(host.querySelector('canvas')).toBeNull()
})

test('a value written as text is as usual', () => {
  expect(TextRenderer.render([1, 2], { category: 'debug' })).toBe('(vector 1 2)')
})
