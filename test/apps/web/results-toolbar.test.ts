import { mount } from '@vue/test-utils'
import { nextTick } from 'vue'
import { getByRole } from '@testing-library/dom'
import { afterEach, describe, expect, test } from 'vitest'
import ResultsToolbar from '../../../src/app/web/components/ResultsToolbar.vue'
import {
  setShowSourceWithOutput,
  showSourceWithOutput,
} from '../../../src/app/web/output-prefs'

describe('ResultsToolbar', () => {
  afterEach(() => {
    setShowSourceWithOutput(false)
  })

  test('it offers the source switch and nothing else', () => {
    // Stepping moved to its own window; the buttons that drove the old
    // in-place trace were left pointing at a mode nothing starts any more.
    const wrapper = mount(ResultsToolbar, {
      attachTo: document.body,
    })
    try {
      const buttons = [...document.querySelectorAll('button')].map((b) =>
        b.getAttribute('aria-label'),
      )
      expect(buttons).toEqual(['Show source with output'])
    } finally {
      wrapper.unmount()
    }
  })

  test('its source switch is the same preference the View menu sets', async () => {
    const wrapper = mount(ResultsToolbar, {
      attachTo: document.body,
    })
    try {
      const toggle = getByRole(document.body, 'switch', {
        name: 'Show source with output',
      })
      expect(toggle).toHaveAttribute('aria-checked', 'false')

      toggle.click()
      await nextTick()
      expect(showSourceWithOutput.value).toBe(true)
      expect(toggle).toHaveAttribute('aria-checked', 'true')

      // Set from elsewhere (the menu does exactly this), the button follows:
      // neither side keeps its own copy of the flag.
      setShowSourceWithOutput(false)
      await nextTick()
      expect(toggle).toHaveAttribute('aria-checked', 'false')
    } finally {
      wrapper.unmount()
    }
  })

  test.each([
    [{ hasTitle: true }, 'Output'],
    [{ hasTitle: true, note: 'Last working run' }, 'OutputLast working run'],
    // A tab or a title bar has the name then.
    [{ hasTitle: false }, ''],
    [{ hasTitle: false, note: 'Last working run' }, 'Last working run'],
  ])('its title for %o is "%s"', (props, title) => {
    expect(mount(ResultsToolbar, { props }).text()).toBe(title)
  })

  test.each([[1, '1 error'], [12, '12 errors']])(
    'with %i errors it says so, and offers to go there', async (errors, words) => {
      const wrapper = mount(ResultsToolbar, { props: { errors } })
      expect(wrapper.get('button.errors').text()).toBe(words)
      await wrapper.get('button.errors').trigger('click')
      expect(wrapper.emitted('goToError')).toHaveLength(1)
    },
  )
})
