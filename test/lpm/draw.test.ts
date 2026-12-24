import { afterEach, describe, expect, test } from 'vitest'
import { drawEnvironment, drawValue } from '../../src/lpm/renderers/draw'
import '../../src/app/web/renderers'
import { drawing_circle } from '../../src/js/image/drawing'
import { runtime_mkCtorFn } from '../../src/js/runtime'
import type { Value } from '../../src/lpm/lang'
import * as U from '../../src/lpm/util'
import { byId, query, required } from '../dom'

// Box-and-pointer drawings of a value (the `draw` branch). Each box a reader
// can land on has an id of the form `<drawing>:<path> <slot>`, which is what
// the arrow keys walk; these pin that walk down.

/** Draws `v` with 7 as the drawing's id, in place of a random one. */
const draw = (v: Value) => drawValue(v, undefined, '7')

/** Shows `el` so that focus and getElementById reach it. */
function show(el: HTMLElement): HTMLElement {
  document.body.appendChild(el)
  return el
}

/** Presses `key` on whatever has focus. */
function press(key: string) {
  const target = document.activeElement
  if (!(target instanceof HTMLElement)) throw new Error('expected focus')
  target.dispatchEvent(new KeyboardEvent('keydown', { key, bubbles: true }))
}

function focused(): string {
  return document.activeElement?.id ?? ''
}

afterEach(() => {
  document.body.replaceChildren()
})

describe('drawing a list', () => {
  test('each cell is a pair of boxes, the last pointing to null', () => {
    show(draw(U.mkList(1, 2, 3)))
    expect(byId('7:0:0 val').className).toBe('scamper-list-box')
    expect(byId('7:0:0 next').className).toBe('scamper-list-box')
    expect(byId('7:0:2 next').className).toBe('scamper-null-box')
    expect(byId('7:0:0 val').ariaLabel).toBe(
      'list pair 0, first element contains 1',
    )
    expect(byId('7:0:2 next').ariaLabel).toBe(
      'list pair 2, second element contains null',
    )
  })

  test('the arrow keys walk along the cells and down into an element', () => {
    show(draw(U.mkList(U.mkList(1), 2)))
    byId('7:0:0 val').focus()
    press('ArrowRight')
    expect(focused()).toBe('7:0:0 next')
    press('ArrowRight')
    expect(focused()).toBe('7:0:1 val')
    press('ArrowLeft')
    expect(focused()).toBe('7:0:0 next')
    press('ArrowLeft')
    expect(focused()).toBe('7:0:0 val')
    press('ArrowDown')
    expect(focused()).toBe('7:0:0:0 val')
    press('ArrowUp')
    expect(focused()).toBe('7:0:0 val')
  })
})

describe('drawing a vector', () => {
  test('each slot is a box labelled with its index', () => {
    show(draw([1, 2]))
    expect(byId('7:0:0 val').className).toBe('scamper-vector-box')
    expect(byId('7:0:1 val').ariaLabel).toBe('vector index 1 contains 2')
  })

  test('the arrow keys move between slots and into a nested vector', () => {
    show(draw([1, [2, 3]]))
    byId('7:0:0 val').focus()
    press('ArrowRight')
    expect(focused()).toBe('7:0:1 val')
    press('ArrowDown')
    expect(focused()).toBe('7:0:1:0 val')
    press('ArrowRight')
    expect(focused()).toBe('7:0:1:1 val')
    press('ArrowUp')
    expect(focused()).toBe('7:0:1 val')
  })
})

describe('drawing a pair', () => {
  test('its two halves are boxes a reader can move between', () => {
    show(draw(U.mkPair(1, 2)))
    expect(byId('7:0:0 val').ariaLabel).toBe(
      'non-list pair element 1 contains 1',
    )
    byId('7:0:0 val').focus()
    press('ArrowRight')
    expect(focused()).toBe('7:0:1 val')
  })
})

describe('drawing a struct', () => {
  const point = (x: Value, y: Value) => U.mkStruct('point', ['x', 'y'], [x, y])

  test('each field is a box named for it', () => {
    show(draw(point(1, 2)))
    expect(byId('7:0:0 val').textContent.trim()).toBe('x')
    expect(byId('7:0:1 val').textContent.trim()).toBe('y')
    expect(byId('7:0:1 val').ariaLabel).toBe('struct y contains 2')
  })

  test('down and up move between fields; right enters a field, left leaves', () => {
    show(draw(point(U.mkList(1), 2)))
    byId('7:0:0 val').focus()
    press('ArrowDown')
    expect(focused()).toBe('7:0:1 val')
    press('ArrowUp')
    expect(focused()).toBe('7:0:0 val')
    press('ArrowRight')
    expect(focused()).toBe('7:0:0:0 val')
    press('ArrowLeft')
    expect(focused()).toBe('7:0:0 val')
  })
})

describe('labels', () => {
  test('a box names the kind of value it holds, "another" for its own', () => {
    show(draw([[1], U.mkList(1), 'hi', U.mkPair(1, 2)]))
    expect(byId('7:0:0 val').ariaLabel).toBe(
      'vector index 0 contains another vector',
    )
    expect(byId('7:0:1 val').ariaLabel).toBe('vector index 1 contains a list')
    expect(byId('7:0:2 val').ariaLabel).toBe(
      'vector index 2 contains a string hi',
    )
    expect(byId('7:0:3 val').ariaLabel).toBe('vector index 3 contains a pair')
  })

  // A student building a tree often writes the leaf's constructor where its
  // value belongs, so the drawing shows it as the leaf they meant.
  test('a struct constructor is an empty struct, any other function a procedure', () => {
    const leaf = runtime_mkCtorFn('leaf', [])
    show(
      draw(
        U.mkList(leaf, (x: Value) => x)),
    )
    expect(byId('7:0:0 val').ariaLabel).toBe(
      'list pair 0, first element contains an empty struct',
    )
    expect(byId('7:0:1 val').ariaLabel).toBe(
      'list pair 1, first element contains a procedure',
    )
  })

  test('a struct field holding a constructor is drawn as a leaf', () => {
    const leaf = runtime_mkCtorFn('leaf', [])
    const drawing = show(
      draw(U.mkStruct('node', ['left'], [leaf])),
    )
    expect(byId('7:0:0 val').ariaLabel).toBe(
      'struct left contains an empty struct',
    )
    expect(drawing.textContent).toContain('empty struct')
  })
})

describe('fixed since the draw branch', () => {
  test('a pair with a null half draws both halves', () => {
    const drawing = show(draw(U.mkPair(null, 1)))
    expect(byId('7:0:0 val').ariaLabel).toBe(
      'non-list pair element 1 contains null',
    )
    expect(byId('7:0:1 val').ariaLabel).toBe(
      'non-list pair element 2 contains 1',
    )
    expect(drawing.textContent).toContain('null')
  })

  test('a vector slot holding null says so', () => {
    const drawing = show(draw([null]))
    expect(drawing.textContent).toContain('null')
  })

  test("a struct's strings are shown as text, not read as markup", () => {
    const drawing = show(
      draw(U.mkStruct('memo', ['body'], ['<b>hi</b>'])),
    )
    expect(drawing.querySelector('b')).toBeNull()
    expect(drawing.textContent).toContain('"<b>hi</b>"')
  })

  test('the arrow keys reach a leaf drawn for a constructor', () => {
    const leaf = runtime_mkCtorFn('leaf', [])
    show(draw(U.mkStruct('node', ['left'], [leaf])))
    byId('7:0:0 val').focus()
    press('ArrowRight')
    expect(focused()).toBe('7:0:0:0 val')
    press('ArrowLeft')
    expect(focused()).toBe('7:0:0 val')
  })

  // Otherwise a panel holding the drawing scrolls as well, which on top of
  // focus moving reads as a jump.
  test('an arrow key that moves focus is not also left to scroll', () => {
    show(draw(U.mkList(1, 2)))
    const box = byId('7:0:0 val')
    box.focus()
    const right = new KeyboardEvent('keydown', {
      key: 'ArrowRight',
      bubbles: true,
      cancelable: true,
    })
    box.dispatchEvent(right)
    expect(right.defaultPrevented).toBe(true)
    // There is nothing above a list's first cell, so up is left alone.
    const up = new KeyboardEvent('keydown', {
      key: 'ArrowUp',
      bubbles: true,
      cancelable: true,
    })
    byId('7:0:0 next').dispatchEvent(up)
    expect(up.defaultPrevented).toBe(false)
  })
})

describe('what a box points to', () => {
  /** The text each arrow of a drawing points to, in the order of its boxes. */
  const values = (el: HTMLElement) =>
    [...el.querySelectorAll(':scope > .scamper-val-box')].map((v) => v.textContent)

  test('a value of every kind is shown, void and procedures too', () => {
    const v = [U.mkChar('a'), undefined, (x: Value) => x, true, null, 'hi', []]
    expect(values(draw(v))).toEqual([
      '#\\a',
      'void',
      'PROCEDURE',
      '#t',
      'null',
      '"hi"',
      '(vector)',
    ])
  })

  test('an empty vector is written out, and said to be empty', () => {
    expect(draw([]).textContent).toBe('(vector)')
    show(draw([[]]))
    expect(byId('7:0:0 val').ariaLabel).toBe(
      'vector index 0 contains an empty vector')
  })

  test('what is over 100 values deep is written as code', () => {
    // Around 700 nested boxes, a browser's tab crashes.
    let v: Value = U.mkList(1, 2)
    for (let i = 0; i < 2000; i++) v = i % 2 === 0 ? [v] : U.mkPair(0, v)
    const drawing = draw(v)
    expect(drawing.querySelectorAll('.scamper-box-row')).toHaveLength(99)
    expect(drawing.textContent).toContain('(vector (pair 0 (vector')
  })

  test('an image is itself, and its struct is not taken apart', () => {
    const drawing = draw(U.mkList(drawing_circle(20, 'solid', 'red')))
    expect(drawing.querySelectorAll('canvas')).toHaveLength(1)
    expect(drawing.querySelector('.scamper-struct-box')).toBeNull()
  })

  test('a value that contains itself is drawn once', () => {
    const v: Value[] = [1]
    v.push(U.mkList(v))
    expect(draw(v).textContent).toContain('[circular]')
  })
})

describe('structs', () => {
  test('a struct says its name', () => {
    const drawing = draw(U.mkStruct('point', ['x'], [1]))
    expect(query(drawing, '.scamper-struct-name').textContent).toBe('point')
    expect(drawing.ariaLabel).toBe('object type struct point')
  })

  test('one with no fields is a box of its name, which the arrow keys reach', () => {
    show(draw(U.mkStruct('node', ['left'], [U.mkStruct('leaf', [], [])])))
    byId('7:0:0 val').focus()
    press('ArrowRight')
    expect(focused()).toBe('7:0:0:0 val')
    expect(byId('7:0:0:0 val').textContent).toBe('leaf')
    expect(byId('7:0:0:0 val').ariaLabel).toBe('struct leaf, which is empty')
  })
})

describe('a long value', () => {
  const numbers = Array.from({ length: 300 }, (_, i) => i)

  test.each([
    ['list', U.mkList(...numbers), 'next'],
    ['vector', numbers, 'val'],
  ])('only the first 30 elements of a %s are drawn', (_kind, v, slot) => {
    const drawing = show(draw(v))
    expect(drawing.querySelectorAll('.scamper-val-box')).toHaveLength(30)
    expect(drawing.textContent).toContain('… 270 more')
    // The count is where the arrow keys would find the next element.
    byId(`7:0:29 ${slot}`).focus()
    press('ArrowRight')
    expect(focused()).toBe('7:0:30 val')
    expect(byId(focused()).ariaLabel).toBe('270 more elements, not drawn')
    press('ArrowLeft')
    expect(focused()).toBe(`7:0:29 ${slot}`)
  })

  test('30 elements are all drawn, and with 31 one is left out', () => {
    const drawing = draw(numbers.slice(0, 30))
    expect(drawing.querySelector('.scamper-more-box')).toBeNull()
    show(draw(numbers.slice(0, 31)))
    expect(byId('7:0:30 val').ariaLabel).toBe('1 more element, not drawn')
  })
})

describe('drawing an environment', () => {
  /** Presses Ctrl and `key`, and @returns whether the browser was stopped. */
  function ctrl(key: string): boolean {
    const target = document.activeElement
    if (!(target instanceof HTMLElement)) throw new Error('expected focus')
    const event = new KeyboardEvent('keydown', {
      key,
      ctrlKey: true,
      bubbles: true,
      cancelable: true,
    })
    target.dispatchEvent(event)
    return event.defaultPrevented
  }

  function labelOf(el: Element | null): string {
    return el?.getAttribute('aria-label') ?? ''
  }

  test('nothing is drawn for no bindings', () => {
    expect(drawEnvironment([]).childElementCount).toBe(0)
  })

  test('each binding is its name pointing to its value, between two markers', () => {
    const env = show(
      drawEnvironment([
        ['x', 5],
        ['s', 'hi'],
        ['lst', U.mkList(1, 2)],
        ['f', (v: Value) => v],
        ['nothing', null],
      ]),
    )
    const rows = [...env.children].map(labelOf)
    expect(rows).toEqual([
      'Begin environment',
      'x points to number',
      's points to string',
      'lst points to list',
      'f points to procedure',
      'nothing points to null',
      'End environment',
    ])
    expect(env.textContent).toContain('x → 5')
    expect(env.textContent).toContain('s → "hi"')
    expect(env.textContent).toContain('f → PROCEDURE')
  })

  test('Ctrl+J and Ctrl+U jump between bindings, from anywhere inside one', () => {
    const env = show(
      drawEnvironment([
        ['lst', U.mkList(1, 2)],
        ['x', 5],
      ]),
    )
    // The stops: the markers, and each binding's drawing.
    const [begin, lst, x, end] = [...env.children].map((row) =>
      row.matches('[role=group]')
        ? required(row.lastElementChild, 'a drawing')
        : row,
    )
    if (!(begin instanceof HTMLElement)) throw new Error('expected a marker')
    begin.focus()
    expect(ctrl('j')).toBe(true)
    expect(document.activeElement).toBe(lst)
    // From a box deep in the list, the jump is still to the next binding.
    query(lst, '.scamper-list-box').focus()
    ctrl('j')
    expect(document.activeElement).toBe(x)
    ctrl('j')
    expect(document.activeElement).toBe(end)
    ctrl('u')
    ctrl('u')
    expect(document.activeElement).toBe(lst)
  })
})
