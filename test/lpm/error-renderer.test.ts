import { mount } from '@vue/test-utils'
import { afterEach, describe, expect, test, vi } from 'vitest'
import { nextTick, ref } from 'vue'
import VueRenderer from '../../src/lpm/renderers/vue'
import ErrorRenderer from '../../src/lpm/renderers/vue/components/ErrorRenderer.vue'
import { ScamperError } from '../../src/lpm/error'
import { mkLoc, mkRange, noRange } from '../../src/lpm/range'
import { ErrorLocatorKey } from '../../src/lpm/renderers/vue/error-locator'

// An error is the one thing in the output someone needs to spot without
// reading it, so it is set apart from the plain monospace every other value
// gets -- and its parts are laid out, message first, rather than flattened into
// toString()'s single `Runtime error [2:1-2:8]: ...` line.
describe('error rendering', () => {
  test('an error picks the error renderer, not the text fallback', () => {
    expect(VueRenderer.render(new ScamperError('Runtime', 'boom'))).toBe(
      ErrorRenderer,
    )
    // Plain Errors too -- a bug escaping the runtime should stand out just as
    // much as a Scamper-level one.
    expect(VueRenderer.render(new Error('boom'))).toBe(ErrorRenderer)
  })

  test('a non-error still renders the ordinary way', () => {
    expect(VueRenderer.render(42)).not.toBe(ErrorRenderer)
    expect(VueRenderer.render('hello')).not.toBe(ErrorRenderer)
  })

  test('it leads with the message, not the phase', () => {
    const wrapper = mount(ErrorRenderer, {
      props: { value: new ScamperError('Runtime', 'Variable not found: x') },
    })
    try {
      // The problem is its own element, so it can be read first and on its own.
      expect(wrapper.find('.error-message').text()).toBe('Variable not found: x')
      // The phase is still there, demoted to the second line.
      expect(wrapper.find('.error-origin').text()).toBe('Runtime error')
      // Not the monospace wrapper every other value uses.
      expect(wrapper.find('code').exists()).toBe(false)
    } finally {
      wrapper.unmount()
    }
  })

  test('a plain Error renders without the parts a ScamperError has', () => {
    const wrapper = mount(ErrorRenderer, { props: { value: new Error('boom') } })
    try {
      expect(wrapper.find('.error-message').text()).toBe('boom')
      expect(wrapper.find('.error-origin').exists()).toBe(false)
    } finally {
      wrapper.unmount()
    }
  })

  test('it reports the source location in words', () => {
    const range = mkRange(mkLoc(2, 1, 12), mkLoc(2, 8, 19))
    const wrapper = mount(ErrorRenderer, {
      props: { value: new ScamperError('Runtime', 'boom', undefined, range) },
    })
    try {
      // Where, not `[2:1-2:8]`: the coordinate range is machinery, and the
      // start is the only part of it a reader acts on.
      expect(wrapper.find('.error-origin').text()).toContain('line 2, column 1')
      expect(wrapper.text()).not.toContain('2:1-2:8')
    } finally {
      wrapper.unmount()
    }
  })

  test('an error from another file names it, and leads with it (#557)', () => {
    // The coordinates are offsets into m.scm, so a student told only the line
    // would look for it in the file they have open.
    const range = mkRange(mkLoc(2, 1, 12), mkLoc(2, 8, 19))
    const wrapper = mount(ErrorRenderer, {
      props: { value: new ScamperError('Runtime', 'boom', 'm.scm', range) },
    })
    try {
      expect(wrapper.find('.error-origin').text()).toContain(
        'in m.scm, line 2, column 1',
      )
    } finally {
      wrapper.unmount()
    }
  })

  test('a rangeless error says nothing about where', () => {
    const wrapper = mount(ErrorRenderer, {
      props: { value: new ScamperError('Runtime', 'boom') },
    })
    try {
      expect(wrapper.find('.error-origin').text()).not.toContain('line')
    } finally {
      wrapper.unmount()
    }
  })
})

// https://github.com/slag-plt/scamper/issues/783
describe('what an error is about', () => {
  test('the procedure is named, and the calls have a line of their own', () => {
    const e = new ScamperError('Runtime', 'expected a pair', undefined, undefined, 'car')
    e.calls = 'in (car 5), called in (f 5)'
    const wrapper = mount(ErrorRenderer, { props: { value: e } })
    expect(wrapper.find('.error-message').text()).toBe('car: expected a pair')
    expect(wrapper.find('.error-calls').text()).toBe('in (car 5), called in (f 5)')
    wrapper.unmount()
  })
})

describe('leading to the code an error is about', () => {
  const range = mkRange(mkLoc(2, 1, 12), mkLoc(2, 8, 19))

  afterEach(() => {
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  function mountWith(e: Error) {
    const locator = { isCurrent: ref(true), mark: vi.fn(), goTo: vi.fn() }
    const wrapper = mount(ErrorRenderer, {
      props: { value: e },
      global: { provide: { [ErrorLocatorKey as symbol]: locator } },
      attachTo: document.body,
    })
    return { locator, wrapper, root: wrapper.find('.error') }
  }

  const located = () => new ScamperError('Runtime', 'boom', undefined, range)

  test('pointing at it marks the code, until the pointer leaves', async () => {
    const { locator, root } = mountWith(located())
    await root.trigger('mouseenter')
    expect(locator.mark).toHaveBeenLastCalledWith(range)
    await root.trigger('mouseleave')
    expect(locator.mark).toHaveBeenLastCalledWith(null)
  })

  test('so does focus, and the mark goes when the error does', async () => {
    const { locator, wrapper, root } = mountWith(located())
    await root.trigger('focusin')
    expect(locator.mark).toHaveBeenLastCalledWith(range)
    wrapper.unmount()
    expect(locator.mark).toHaveBeenLastCalledWith(null)
  })

  test('a click anywhere on it goes there, once', async () => {
    const { locator, wrapper } = mountWith(located())
    await wrapper.find('.error-message').trigger('click')
    expect(locator.goTo).toHaveBeenCalledExactlyOnceWith(range)
  })

  test('the place is a button, which goes there once', async () => {
    const { locator, wrapper } = mountWith(located())
    const button = wrapper.find('button')
    expect(button.text()).toBe('line 2, column 1')
    await button.trigger('click')
    expect(locator.goTo).toHaveBeenCalledExactlyOnceWith(range)
  })

  test('selecting some of the message to copy it does not', async () => {
    const { locator, wrapper } = mountWith(located())
    const message = wrapper.find('.error-message')
    window.getSelection()?.selectAllChildren(message.element)
    await message.trigger('click')
    expect(locator.goTo).not.toHaveBeenCalled()
    // The button is only ever for going there, and leaves the selection alone.
    await wrapper.find('button').trigger('click')
    expect(locator.goTo).toHaveBeenCalledExactlyOnceWith(range)
  })

  test('an edit since the run ends it', async () => {
    const { locator, wrapper, root } = mountWith(located())
    locator.isCurrent.value = false
    await nextTick()
    expect(wrapper.find('button').exists()).toBe(false)
    expect(wrapper.find('.error-origin').text()).toContain('line 2, column 1')
    await root.trigger('mouseenter')
    await root.trigger('click')
    expect(locator.mark).not.toHaveBeenCalled()
    expect(locator.goTo).not.toHaveBeenCalled()
  })

  test.each([
    ['in another file', new ScamperError('Runtime', 'boom', 'm.scm', range)],
    ['with no place', new ScamperError('Runtime', 'boom', undefined, noRange)],
    ['of Javascript', new Error('boom')],
  ])('an error %s leads nowhere', async (_what, e) => {
    const { locator, wrapper, root } = mountWith(e)
    expect(wrapper.find('button').exists()).toBe(false)
    await root.trigger('mouseenter')
    await root.trigger('click')
    expect(locator.mark).not.toHaveBeenCalled()
    expect(locator.goTo).not.toHaveBeenCalled()
  })
})
