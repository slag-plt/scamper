import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test } from 'vitest'
import { nextTick } from 'vue'
import ReplWindow from '../../../src/app/web/components/ReplWindow.vue'
import TraceWindow from '../../../src/app/web/components/TraceWindow.vue'
import ValuesWindow from '../../../src/app/web/components/ValuesWindow.vue'
import { setValueCategory } from '../../../src/app/web/output-prefs'
import { drawing_circle } from '../../../src/js/image/drawing'
import { Env, noRange } from '../../../src/lpm'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'

await initialize()

// Which of the IDE's windows follow the choice of how to show values (#779).
// The output pane needs a real layout: see value-categories.browser.test.ts.

const circle = drawing_circle(20, 'solid', 'red')

const mountRepl = () =>
  mount(ReplWindow, {
    attachTo: document.body,
    props: {
      entries: [
        {
          id: 0,
          source: 'c',
          values: [circle],
          programs: [],
          isRunning: false,
          ran: true,
          env: Env.empty,
        },
      ],
      banner: '',
      isBusy: false,
    },
  })

const mountValues = () =>
  mount(ValuesWindow, {
    attachTo: document.body,
    props: {
      isStale: false,
      snapshot: {
        kind: 'values',
        expression: 'c',
        range: noRange,
        examples: ['(f 1)'],
        example: 0,
        params: [],
        rows: [{ args: [], finished: true, value: circle }],
        started: true,
        end: null,
      },
    },
  })

const mountTrace = () =>
  mount(TraceWindow, {
    attachTo: document.body,
    props: { source: 'c', steps: [circle] },
  })

const pictures = () => document.querySelectorAll('canvas').length

let unmount: () => void

beforeEach(() => { setValueCategory('default') })

afterEach(() => {
  unmount()
  setValueCategory('default')
  document.body.innerHTML = ''
})

describe('choosing text', () => {
  test.each([
    ['the REPL', mountRepl],
    ['the Values panel', mountValues],
  ])('changes what %s already shows', async (_name, mountWindow) => {
    const wrapper = mountWindow()
    unmount = () => { wrapper.unmount() }
    expect(pictures()).toBe(1)
    setValueCategory('text')
    await nextTick()
    expect(pictures()).toBe(0)
    expect(document.body.textContent).toContain('(ellipse 20 20')
  })

  test('leaves the step window as it is', async () => {
    const wrapper = mountTrace()
    unmount = () => { wrapper.unmount() }
    setValueCategory('text')
    await nextTick()
    expect(pictures()).toBe(1)
  })
})
