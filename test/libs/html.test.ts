import { describe, expect, test, vi } from 'vitest'
import { runProgram } from './harness.js'
import {
  html_button,
  html_buttonQ,
  html_isElement,
  html_onKeydown,
  html_tag,
  html_tagSetChildren,
  html_textArea,
  html_textAreaGet,
  html_textAreaQ,
} from '../../src/js/html/index.js'
import { test_testResultOk } from '../../src/js/test/index.js'
import * as L from '../../src/lpm/index.js'

// html.scm binds directly to the DOM. Every HTMLElement prints as
// '[HTMLElement]' via runProgram, whatever its tag, attributes or children, so
// tests that need to inspect those go through the html_* functions directly
// instead. (#545 made the printed form match what `toString` has always said;
// before it, the same element came out '[Blob: {}]' here.)

test('no program makes a meta element, which is for the whole page', async () => {
  for (const name of ['meta', 'META']) {
    expect(await runProgram(`(import html) (tag "${name}")`)).toEqual([
      expect.stringContaining('a program cannot make a meta element'),
    ])
  }
})

describe('element?', () => {
  test('is true for any HTML element', async () => {
    expect(await runProgram(`
    (import html)
    (element? (tag "div"))
    (element? (button "Click" (lambda () #t)))
    `)).toEqual(['#t', '#t'])
  })

  test('is false for non-element values', async () => {
    expect(await runProgram(`
    (import html)
    (element? 5)
    (element? "div")
    (element? #t)
    (element? (list 1 2 3))
    (element? (pair 1 2))
    `)).toEqual(['#f', '#f', '#f', '#f', '#f'])
  })
})

describe('text-area?', () => {
  test('is true for a value made by text-area', () => {
    expect(html_textAreaQ(html_textArea('my-id'))).toBe(true)
  })

  test('is false for non-text-area values', () => {
    expect(html_textAreaQ(html_tag('div'))).toBe(false)
    expect(html_textAreaQ(5)).toBe(false)
    expect(html_textAreaQ('textarea')).toBe(false)
    expect(html_textAreaQ(null)).toBe(false)
  })
})

describe('text-area', () => {
  test('creates a text-area element with the given id', () => {
    const ta = html_textArea('my-id')
    expect(html_isElement(ta)).toBe(true)
    expect(html_textAreaQ(ta)).toBe(true)
    expect(ta.tagName).toBe('TEXTAREA')
    expect(ta.id).toBe('my-id')
  })
})

describe('text-area-get', () => {
  test('returns the text area\'s current text content', () => {
    const ta = document.createElement('textarea')
    ta.textContent = 'hello world'
    expect(html_textAreaGet(ta)).toBe('hello world')
  })

  test('reflects updates to textContent', () => {
    const ta = document.createElement('textarea')
    ta.textContent = 'first'
    expect(html_textAreaGet(ta)).toBe('first')
    ta.textContent = 'second'
    expect(html_textAreaGet(ta)).toBe('second')
  })
})

describe('button?', () => {
  test('is true for a value made by button', async () => {
    expect(await runProgram(`
    (import html)
    (button? (button "Click" (lambda () #t)))
    `)).toEqual(['#t'])
  })

  test('is false for non-button values', async () => {
    expect(await runProgram(`
    (import html)
    (button? (tag "div"))
    (button? 5)
    (button? "button")
    (button? (list 1 2 3))
    `)).toEqual(['#f', '#f', '#f', '#f'])
  })
})

describe('button', () => {
  test('creates a button element with the given label', () => {
    const b = html_button('Click me', () => undefined)
    expect(html_isElement(b)).toBe(true)
    expect(html_buttonQ(b)).toBe(true)
    expect(b.textContent).toBe('Click me')
  })

  test('registers a click listener', () => {
    const spy = vi.spyOn(HTMLButtonElement.prototype, 'addEventListener')
    html_button('Click me', () => undefined)
    // Registered via addEventListener (with the run's AbortSignal in the options
    // object) so the listener is torn down when the program is re-run/stopped.
    expect(spy).toHaveBeenCalledWith(
      'click',
      expect.any(Function),
      expect.any(Object),
    )
    spy.mockRestore()
  })

  // L.callScamperFn (src/lpm/lang.ts) now unconditionally throws, so
  // button's callback invocation can't be tested end-to-end (#248).
  test.skip('invokes the Scamper callback when clicked')
})

describe('tag', () => {
  test('creates an element with the given tag name', () => {
    const elt = html_tag('div')
    expect(elt.tagName).toBe('DIV')
    expect(elt.attributes.length).toBe(0)
    expect(elt.textContent).toBe('')
  })

  test('sets textContent from a string child', () => {
    const elt = html_tag('span', 'hello')
    expect(elt.textContent).toBe('hello')
  })

  test('appends an HTMLElement child', () => {
    const child = html_tag('span', 'inner')
    const elt = html_tag('div', child)
    expect(elt.children.length).toBe(1)
    expect(elt.children[0]).toBe(child)
  })

  test('sets attributes from a leading attribute list and keeps the remaining children', () => {
    const attrs = L.mkList(L.mkPair('id', 'my-id'), L.mkPair('class', 'my-class'))
    const elt = html_tag('a', attrs, 'link text')
    expect(elt.getAttribute('id')).toBe('my-id')
    expect(elt.getAttribute('class')).toBe('my-class')
    expect(elt.textContent).toBe('link text')
  })

  test('a non-list first argument is treated as a child, not an attribute list', () => {
    const elt = html_tag('div', 'not a list')
    expect(elt.attributes.length).toBe(0)
    expect(elt.textContent).toBe('not a list')
  })

  test('throws when an attribute value is not a string', () => {
    const attrs = L.mkList(L.mkPair('data-x', 5))
    expect(() => html_tag('div', attrs)).toThrow(/attribute value must be a string/)
  })

  test('throws when an attribute name is not a string', () => {
    const attrs = L.mkList(L.mkPair(5, 'five'))
    expect(() => html_tag('div', attrs)).toThrow(/attribute must be a string/)
  })

  test('writes the value it rejects as code', () => {
    const result = test_testResultOk('adds')
    expect(() => html_tag('div', L.mkList(L.mkPair(result, 'x'))))
      .toThrow('attribute must be a string: (test-result-ok "adds")')
    expect(() => html_tag('div', L.mkList(L.mkPair('x', result))))
      .toThrow('attribute value must be a string: (test-result-ok "adds")')
  })
})

describe('tag-set-children!', () => {
  test('replaces existing children with the given ones, in order', () => {
    const elt = html_tag('div', html_tag('p', 'old'))
    const c1 = html_tag('span', 'a')
    const c2 = html_tag('span', 'b')
    html_tagSetChildren(elt, c1, c2)
    expect(elt.children.length).toBe(2)
    expect(elt.children[0]).toBe(c1)
    expect(elt.children[1]).toBe(c2)
    expect(elt.textContent).toBe('ab')
  })

  test('clears all children when given none', () => {
    const elt = html_tag('div', html_tag('p', 'old'))
    html_tagSetChildren(elt)
    expect(elt.children.length).toBe(0)
    expect(elt.textContent).toBe('')
  })

  test('throws when elt is not an HTML element', () => {
    expect(() => { html_tagSetChildren(42 as unknown as HTMLElement) }).toThrow(/expected an HTML element as the first argument/)
  })

  test('throws when a child is nothing to show', () => {
    const elt = html_tag('div')
    expect(() => { html_tagSetChildren(elt, 'not an element') })
      .toThrow(/expected an HTML element, a drawing or a scene as the first child, received "not an element"/)
  })
})

describe('on-keydown!', () => {
  test('registers a keydown listener on window', () => {
    const spy = vi.spyOn(window, 'addEventListener')
    html_onKeydown(() => undefined)
    // Registered with the run's AbortSignal in the options object so the listener
    // is torn down when the program is re-run/stopped.
    expect(spy).toHaveBeenCalledWith(
      'keydown',
      expect.any(Function),
      expect.any(Object),
    )
    spy.mockRestore()
  })

  // L.callScamperFn (src/lpm/lang.ts) now unconditionally throws, so
  // on-keydown!'s callback invocation can't be tested end-to-end (#248).
  test.skip('invokes the Scamper callback with the pressed key')
})
