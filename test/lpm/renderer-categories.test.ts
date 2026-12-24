import { mount } from '@vue/test-utils'
import { afterEach, describe, expect, test, vi } from 'vitest'
import { defineComponent, h, nextTick, ref } from 'vue'
import { drawing_circle } from '../../src/js/image/drawing'
import type { Value } from '../../src/lpm'
import { ScamperError } from '../../src/lpm/error'
import { ConsoleOutput } from '../../src/lpm/output'
import { HTMLDisplay } from '../../src/lpm/output/html'
import {
  type Category,
  Renderer,
  type RenderOptions,
} from '../../src/lpm/renderers'
import HtmlRenderer from '../../src/lpm/renderers/html'
import TextRenderer, * as Text from '../../src/lpm/renderers/text'
import VueRenderer from '../../src/lpm/renderers/vue'
import { RenderOptionsKey } from '../../src/lpm/renderers/vue/render-options'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import * as U from '../../src/lpm/util'
import { initialize } from '../../src/scamper'
import FormattedValue from '../../src/scheme/ast-components/FormattedValue.vue'
import { query } from '../dom'
import { runProgramValues } from '../harness'

await initialize()

const circle = drawing_circle(20, 'solid', 'red')
// A drawing is written as what it is made of, not as the call that made it.
const CIRCLE = '(ellipse 20 20 "solid" (rgb 255 0 0 255))'

/** What a renderer of these tests draws in the IDE. */
const Marker = defineComponent({ render: () => h('hr') })

/** A struct of its own kind for each test, since the renderers are shared. */
let kinds = 0

function newKind() {
  const kind = `kind-${(kinds++).toString()}`
  return {
    is: (v: Value) => U.isStructKind(v, kind),
    value: U.mkStruct(kind, ['x'], [1]),
    code: `(${kind} 1)`,
  }
}

/** Mounts `value` as a panel showing `category` would. */
function mountValue(
  value: Value,
  category: Category,
  component: typeof ValueRenderer = ValueRenderer,
) {
  const options = ref<RenderOptions>({ category })
  const host = document.createElement('div')
  mount(component, {
    props: { value },
    global: { provide: { [RenderOptionsKey as symbol]: options } },
    attachTo: host,
  })
  return { host, options }
}

describe('registering a renderer for a category', () => {
  class Plain extends Renderer<string> {
    render = () => ''
  }
  const found = (r: Plain, category?: Category) =>
    r.getCustomRendererFor(1, category)?.(1, () => '', {})

  test('it goes in `default` when no category is named', () => {
    const r = new Plain()
    r.registerCustomRenderer(() => true, () => 'usual')
    expect(found(r)).toBe('usual')
    expect(found(r, 'debug')).toBeUndefined()
  })

  test('it goes in every category named, and in no other', () => {
    const r = new Plain()
    r.registerCustomRenderer(() => true, () => 'both', 'debug', 'text')
    expect(found(r)).toBeUndefined()
    expect(found(r, 'debug')).toBe('both')
    expect(found(r, 'text')).toBe('both')
  })
})

describe('choosing a category', () => {
  test('its renderer is used, for a nested value too', () => {
    const { is, value } = newKind()
    const text = new Text.Renderer()
    text.registerCustomRenderer(is, () => 'usual')
    text.registerCustomRenderer(is, () => 'debugged', 'debug')
    expect(text.render(U.mkList(value))).toBe('(list usual)')
    expect(text.render(U.mkList(value), { category: 'debug' })).toBe(
      '(list debugged)',
    )
  })

  test('a value it has nothing for is shown as usual', () => {
    const { is, value } = newKind()
    const text = new Text.Renderer()
    text.registerCustomRenderer(is, () => 'usual')
    expect(text.render(U.mkList(value, 2), { category: 'debug' })).toBe(
      '(list usual 2)',
    )
  })

  test('its renderer comes before the way a built-in shape is drawn', () => {
    // A category can say how to draw a list, which no `default` renderer can.
    let last: RenderOptions | undefined
    const mark = (_v: Value, _render: unknown, options: RenderOptions) => {
      last = options
      return document.createElement('hr')
    }
    const { value } = newKind()
    const marked = (v: Value) => U.isList(v) && v !== null && v.head === value
    HtmlRenderer.registerCustomRenderer(marked, mark, 'text')
    const list = U.mkList(value)
    expect(HtmlRenderer.render(list).tagName).toBe('CODE')
    expect(HtmlRenderer.render(list, { category: 'text' }).tagName).toBe('HR')
    expect(last).toEqual({ category: 'text' })
  })

  test('the same holds for the components of the IDE', () => {
    const { is, value, code } = newKind()
    VueRenderer.registerCustomRenderer(
      (v) => U.isArray(v) && is(v[0]), () => Marker, 'text')
    expect(mountValue([value], 'default').host.textContent).toBe(
      `(vector ${code})`,
    )
    expect(mountValue([value], 'text').host.querySelector('hr')).not.toBeNull()
  })
})

describe('the text category', () => {
  const both: [string, (v: Value) => Element][] = [
    ['in a page', (v) => {
      const host = document.createElement('div')
      host.append(HtmlRenderer.render(v, { category: 'text' }))
      return host
    }],
    ['in the IDE', (v) => mountValue(v, 'text').host],
    ['laid out as code', (v) => mountValue(v, 'text', FormattedValue).host],
  ]

  test.each(both)('%s, a picture is written as its code', (_where, show) => {
    const shown = show(circle)
    expect(shown.textContent).toBe(CIRCLE)
    expect(shown.querySelector('canvas')).toBeNull()
  })

  test.each(both)('%s, so is one inside a list', (_where, show) => {
    expect(show(U.mkList(1, circle)).textContent).toBe(`(list 1 ${CIRCLE})`)
  })

  test.each(both)('%s, an element is still that element', (_where, show) => {
    // Such as a button, which the program needs to work.
    const button = document.createElement('button')
    expect(show(U.mkList(button)).contains(button)).toBe(true)
  })

  test.each(both)('%s, void still shows nothing', (_where, show) => {
    expect(show(undefined).textContent).toBe('')
  })

  test.each(both)('%s, a file chooser still works', async (_where, show) => {
    const [chooser] = await runProgramValues('(with-file-chooser (lambda (s) s))')
    expect(show(chooser).querySelector('input[type=file]')).not.toBeNull()
  })

  test('in the IDE, an error is still marked as one', () => {
    const { host } = mountValue(new ScamperError('Runtime', 'boom'), 'text')
    expect(query(host, '.error').textContent).toContain('boom')
  })

  test.each(both)('%s, a test result stays in words, its values as code', (_where, show) => {
    const result = U.mkStruct('test-result-error-expected',
      ['desc', 'expected', 'actual'], ['draws', circle, 1])
    expect(show(result).querySelector('.test-result')).not.toBeNull()
    expect(show(result).textContent.replace(/\s+/g, ' ')).toContain(
      `Expected ${CIRCLE}, received 1`)
  })
})

describe('where a category is chosen', () => {
  test('an HTML display shows all it is sent in its own', () => {
    const root = document.createElement('div')
    const display = new HTMLDisplay(root, { category: 'text' })
    display.send(circle)
    expect(root.textContent).toBe(CIRCLE)
  })

  test('the console writes with the renderers of its own', () => {
    const { is, value } = newKind()
    TextRenderer.registerCustomRenderer(is, () => 'words', 'text')
    const log = vi.spyOn(console, 'log').mockImplementation(() => undefined)
    new ConsoleOutput({ category: 'text' }).send(value)
    new ConsoleOutput().send(value)
    expect(log.mock.calls[0]).toEqual(['words'])
    expect(log.mock.calls[1]).not.toEqual(['words'])
    log.mockRestore()
  })

  test('the renderer that writes a picture as text knows the category', () => {
    const { is, value } = newKind()
    HtmlRenderer.registerCustomRenderer(is, () =>
      document.createElement('canvas'),
    )
    VueRenderer.registerCustomRenderer(is, () => Marker)
    TextRenderer.registerCustomRenderer(is, () => 'words', 'text')
    expect(mountValue(value, 'text').host.textContent).toBe('words')
    expect(mountValue(value, 'text', FormattedValue).host.textContent).toBe('words')
    expect(HtmlRenderer.render(value, { category: 'text' }).textContent).toBe(
      'words',
    )
  })

  test('another choice draws what is already there again', async () => {
    const { host, options } = mountValue(U.mkList(circle), 'default')
    expect(host.querySelectorAll('canvas')).toHaveLength(1)
    options.value = { category: 'text' }
    await nextTick()
    expect(host.querySelectorAll('canvas')).toHaveLength(0)
    expect(host.textContent).toBe(`(list ${CIRCLE})`)
    options.value = { category: 'default' }
    await nextTick()
    expect(host.querySelectorAll('canvas')).toHaveLength(1)
  })
})

afterEach(() => {
  document.body.innerHTML = ''
})
