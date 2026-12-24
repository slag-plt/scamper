/**
 * Box-and-pointer drawings of Scamper values: lists, pairs, vectors and
 * structs, nested to any depth, each box labelled for a screen reader and
 * reachable with the arrow keys.
 *
 * Every box a reader can land on has an id `<drawing>:<path> <slot>`.
 * `<drawing>` is unique to one drawing; `<path>` is the indices down from its
 * root, so `0:2:1` is element 1 of element 2; `<slot>` is `val` for a box
 * holding a value and `next` for a list cell's pointer. The arrow keys move by
 * computing the id to go to (see keyHandler), so the two change together.
 *
 * These are what the `debug` category draws (#779, see debug.ts), and what the
 * Environment panel is made of. They come from the `draw` branch (summer 2026),
 * whose experiments that nothing called were left behind at commit a99675e
 * (`git show a99675e:<path>`):
 * + src/lpm/renderers/vue/components/ListDrawer.vue and DrawStrategy in
 *   src/lpm/renderers/vue.ts, a list drawn in text, `[ 1 ][ ―]―▶`;
 * + DrawStart in src/lpm/trace.ts, src/lpm/DrawStartRenderer.vue and
 *   src/lpm/renderers/vue/DrawValueRenderer.vue;
 * + the stack visualizer at the end of Thread.draw() in src/lpm/thread.ts,
 *   which drew the current frame's top value while stepping.
 */
import * as L from '../lang'
import * as U from '../util'
import HtmlRenderer from './html'
import type { ProgramRenderers } from '../program-renderers'
import { mkDraw } from './loops'
import MessageRenderer from './message'
import TextRenderer from './text'
import './draw.css'

/** How many elements of a list or vector are drawn; the rest are counted. */
const MAX_DRAWN = 30

/**
 * How deep a value is drawn; the rest is written as code. The boxes are nested
 * elements, and a page with some 700 of them crashes the browser's tab.
 */
const MAX_DEPTH = 100

/**
 * @returns whether `v` is drawn as boxes. A struct with a renderer of its own,
 *   such as an image, is not: that shows it better.
 */
export function isBoxed(v: L.Value): boolean {
  return (
    U.isList(v) ||
    U.isPair(v) ||
    U.isArray(v) ||
    (U.isStruct(v) && !HtmlRenderer.hasCustomRendererFor(v))
  )
}

/** Gives `el` its screen reader text, as both its label and its description. */
function label(el: HTMLElement, text: string) {
  el.setAttribute('aria-label', text)
  el.setAttribute('aria-description', text)
}

/** The kinds of value that hold others, and so are drawn as boxes. */
type Container = 'list' | 'pair' | 'vector' | 'struct'

/**
 * What a box holding `v` is said to contain, for its label.
 *
 * @param within the kind of value the box belongs to, so that one nested in
 *        its own kind is "another" of them.
 */
function describe(v: L.Value, within: Container): string {
  const kind = (k: Container) => (k === within ? `another ${k}` : `a ${k}`)
  if (U.isNull(v)) return 'null'
  if (U.isList(v)) return kind('list')
  if (U.isPair(v)) return kind('pair')
  if (U.isArray(v)) return v.length === 0 ? 'an empty vector' : kind('vector')
  if (U.isString(v)) return `a string ${v}`
  if (U.isStruct(v) && isBoxed(v)) return kind('struct')
  // A constructor where its struct belongs: a leaf of a tree, in a student's
  // eyes, so it is drawn as one (see drawAt).
  if (U.structFnRoleOf(v) === 'constructor') return 'an empty struct'
  if (U.isFunction(v)) return 'a procedure'
  return MessageRenderer.render(v)
}

function mkDiv(className: string, ...children: (Node | string)[]): HTMLElement {
  const div = document.createElement('div')
  div.className = className
  div.append(...children)
  return div
}

/** Makes what an arrow points to that is not boxes but words. */
const mkText = (text: string) => mkDiv('scamper-box-text', text)

/** One drawing, while it is being made. */
interface Drawing {
  /** Begins the id of each of its boxes, so no other drawing has them. */
  id: string
  /** Draws the value found at `path`, whatever it is. */
  draw: (v: L.Value, path: string) => HTMLElement
}

/** Makes a box that a reader can land on and leave with the arrow keys. */
function mkBox(
  className: string,
  id: string,
  mode: 'vector' | 'list' | 'struct',
  said: string,
): HTMLElement {
  const box = mkDiv(className)
  box.id = id
  box.tabIndex = 0
  label(box, said)
  box.addEventListener('keydown', (event) => {
    if (keyHandler(event.key, box, mode)) event.preventDefault()
  })
  return box
}

/**
 * Where an arrow key goes from `box`, by the ids described at the top of this
 * file.
 *
 * @param mode how the box's drawing is laid out: a vector's boxes (and a
 *        pair's, which are drawn as a vector of two) go right to the next
 *        element and down into one; a struct's go down to the next field and
 *        right into one; a list's alternate between a cell's value and its
 *        pointer to the next cell.
 * @returns whether focus moved, so the key can be kept from scrolling too.
 */
function keyHandler(
  key: string,
  box: HTMLElement,
  mode: 'vector' | 'list' | 'struct',
): boolean {
  const loc = box.id
  const path = loc.substring(0, loc.lastIndexOf(' '))
  const parentPath = loc.substring(0, loc.lastIndexOf(':'))
  const index = Number(
    loc.substring(loc.lastIndexOf(':') + 1, loc.lastIndexOf(' ')),
  )
  const child = `${path}:0 val`
  const parent = `${parentPath} val`
  const sibling = (offset: number, slot: 'val' | 'next') =>
    `${parentPath}:${index + offset} ${slot}`

  const find = (id: string) => document.getElementById(id)
  const isStruct = (el: HTMLElement | null) =>
    el?.className.includes('struct') ?? false
  let moved = false
  /** Focuses `id`, if there is such a box; @returns whether there was. */
  const go = (id: string) => {
    const el = find(id)
    el?.focus()
    moved ||= el !== null
    return el !== null
  }
  // Up out of a value goes to whatever holds it, unless that is a struct's
  // field, which right and left move in and out of instead.
  const goUnlessStruct = (id: string) => {
    if (!isStruct(find(id))) go(id)
  }
  const goIfStruct = (id: string) => {
    if (isStruct(find(id))) go(id)
  }

  if (mode === 'vector') {
    if (key === 'ArrowDown') go(child)
    else if (key === 'ArrowUp') goUnlessStruct(parent)
    else if (key === 'ArrowRight') go(sibling(1, 'val'))
    else if (key === 'ArrowLeft') {
      if (!go(sibling(-1, 'val'))) goIfStruct(parent)
    }
  } else if (mode === 'struct') {
    if (key === 'ArrowDown') go(sibling(1, 'val'))
    else if (key === 'ArrowUp') {
      if (!go(sibling(-1, 'val'))) goUnlessStruct(parent)
    } else if (key === 'ArrowRight') go(child)
    else if (key === 'ArrowLeft') goIfStruct(parent)
  } else if (loc.endsWith(' val')) {
    // the first box of a list cell, holding its element
    if (key === 'ArrowDown') go(child)
    else if (key === 'ArrowUp') goUnlessStruct(parent)
    else if (key === 'ArrowRight') go(`${path} next`)
    else if (key === 'ArrowLeft') {
      if (!go(sibling(-1, 'next'))) goIfStruct(parent)
    }
  } else if (loc.endsWith(' next')) {
    // the second box of a list cell, pointing to the next one
    if (key === 'ArrowDown') go(child)
    else if (key === 'ArrowUp') goUnlessStruct(parent)
    else if (key === 'ArrowRight') go(sibling(1, 'val'))
    else if (key === 'ArrowLeft') {
      if (!go(`${path} val`)) goIfStruct(parent)
    }
  }
  return moved
}

/** The arrow to the right, from a list's cell to the next or a field to its value. */
function mkArrow(): HTMLElement {
  const arrow = mkDiv('scamper-list-arrow')
  arrow.setAttribute('aria-hidden', 'true')
  return arrow
}

/**
 * Lays boxes out in a row, each with an arrow down to its value. The values are
 * stairs going up to the right, so none is in the way of another's arrow.
 *
 * @param boxes the boxes, with nothing to point to for one that only says how
 *        many elements were left out.
 */
function drawRow(
  kind: 'list' | 'vector' | 'pair',
  boxes: { box: HTMLElement; value?: HTMLElement }[],
): HTMLElement {
  const row = mkDiv(`scamper-box-row scamper-${kind}-row`)
  row.tabIndex = 0
  label(row, `object type ${kind}`)
  // The last column has the width that the values need beyond the boxes'.
  row.style.gridTemplateColumns = `repeat(${boxes.length}, var(--box-step)) auto`
  boxes.forEach(({ box, value }, i) => {
    box.style.gridArea = `1 / ${i + 1}`
    row.append(box)
    if (value === undefined) return
    // The boxes are in the first row, and every arrow is as long as the second.
    const stair = boxes.length - i + 2
    const stem = mkDiv('scamper-arrow-stem')
    stem.style.gridArea = `2 / ${i + 1} / ${stair}`
    const held = mkDiv('scamper-val-box', value)
    held.style.gridArea = `${stair} / ${i + 1} / auto / -1`
    row.append(stem, held)
  })
  return row
}

/** Says how many elements were left out, where the next one would be. */
function drawRest(
  left: number,
  id: string,
  mode: 'vector' | 'list',
): { box: HTMLElement }[] {
  if (left <= 0) return []
  const elements = left === 1 ? 'element' : 'elements'
  const box = mkBox('scamper-more-box', id, mode, `${left} more ${elements}, not drawn`)
  box.textContent = `… ${left} more`
  return [{ box }]
}

/** Draws a vector as a row of numbered boxes. */
function drawVector(v: L.Vector, path: string, { id, draw }: Drawing): HTMLElement {
  const boxId = (i: number) => `${id}:${path}:${i} val`
  const boxes = v.slice(0, MAX_DRAWN).map((e: L.Value, i) => {
    const index = mkDiv('scamper-index-box', String(i))
    index.setAttribute('aria-hidden', 'true')
    const said = `vector index ${i} contains ${describe(e, 'vector')}`
    return {
      box: mkDiv('', index, mkBox('scamper-vector-box', boxId(i), 'vector', said)),
      value: draw(e, `${path}:${i}`),
    }
  })
  const rest = drawRest(v.length - MAX_DRAWN, boxId(MAX_DRAWN), 'vector')
  return drawRow('vector', [...boxes, ...rest])
}

/** Draws a pair that is not a list as two boxes side by side. */
function drawPair(v: L.Pair, path: string, { id, draw }: Drawing): HTMLElement {
  const boxes = [v.fst, v.snd].map((e, i) => {
    const said = `non-list pair element ${i + 1} contains ${describe(e, 'pair')}`
    return {
      box: mkBox('scamper-vector-box', `${id}:${path}:${i} val`, 'vector', said),
      value: draw(e, `${path}:${i}`),
    }
  })
  return drawRow('pair', boxes)
}

/**
 * Draws a list as a chain of cells, each a box for its element and a box
 * pointing to the next cell, the last pointing to null.
 */
function drawList(v: L.List, path: string, { id, draw }: Drawing): HTMLElement {
  const elements = U.listToVector(v)
  const boxId = (i: number, slot: string) => `${id}:${path}:${i} ${slot}`
  const boxes = elements.slice(0, MAX_DRAWN).map((e, i) => {
    const isLast = i === elements.length - 1
    const value = mkBox('scamper-list-box', boxId(i, 'val'), 'list',
      `list pair ${i}, first element contains ${describe(e, 'list')}`)
    const next = mkBox(isLast ? 'scamper-null-box' : 'scamper-list-box', boxId(i, 'next'), 'list',
      `list pair ${i}, second element contains ${isLast ? 'null' : 'a list pair'}`)
    return {
      box: mkDiv('scamper-list-cell', value, next, ...(isLast ? [] : [mkArrow()])),
      value: draw(e, `${path}:${i}`),
    }
  })
  const rest = drawRest(elements.length - MAX_DRAWN, boxId(MAX_DRAWN, 'val'), 'list')
  return drawRow('list', [...boxes, ...rest])
}

/** Draws a struct with nothing in it as one box saying so. */
function drawEmpty(text: string, said: string, path: string, id: string): HTMLElement {
  // Inside the path, so that the arrow keys go to it as to a first field.
  const box = mkBox('scamper-struct-box scamper-empty-box', `${id}:${path}:0 val`, 'struct', said)
  box.textContent = text
  return box
}

/**
 * Draws a struct as its name above a column of boxes, one for each field, each
 * with an arrow right to the value it holds.
 */
function drawStruct(v: L.Struct, path: string, { id, draw }: Drawing): HTMLElement {
  const name = v[L.structKind]
  const fields = U.getFieldsOfStruct(v)
  if (fields.length === 0) {
    return drawEmpty(name, `struct ${name}, which is empty`, path, id)
  }
  const struct = mkDiv('scamper-struct-fields', mkDiv('scamper-struct-name', name))
  struct.tabIndex = 0
  label(struct, `object type struct ${name}`)
  fields.forEach((field, i) => {
    const said = `struct ${field} contains ${describe(v[field], 'struct')}`
    const box = mkBox('scamper-struct-box', `${id}:${path}:${i} val`, 'struct', said)
    box.textContent = field
    struct.append(
      mkDiv('scamper-struct-field', box),
      mkArrow(),
      mkDiv('scamper-struct-value', draw(v[field], `${path}:${i}`)),
    )
  })
  return struct
}

/**
 * Draws any value: a list, pair, vector or struct as boxes and pointers, and
 * anything else as what is shown for it.
 *
 * @param render shows a value that is not boxes, but may not be text either,
 *        such as an image.
 * @param id begins the id of every box in the drawing.
 * @param program the program's renderers, for the values inside `value`.
 */
export function drawValue(
  value: L.Value,
  render: (v: L.Value) => HTMLElement = (v) =>
    HtmlRenderer.render(v, { category: 'debug', program }),
  id = String(Math.random()),
  program?: ProgramRenderers,
): HTMLElement {
  /** Whether `render` shows `v`, and so looks for a renderer itself. */
  const isRendered = (v: L.Value) =>
    typeof v === 'object' && !U.isNull(v) && !U.isChar(v) &&
    !U.isFunction(v) && !isBoxed(v)
  const drawAt = (v: L.Value, path: string): HTMLElement => {
    if (U.isNull(v)) return mkText('null')
    if (isBoxed(v) && path.split(':').length > MAX_DEPTH) {
      return mkText(MessageRenderer.render(v))
    }
    if (U.isList(v)) return drawList(v, path, drawing)
    if (U.isPair(v)) return drawPair(v, path, drawing)
    if (U.isArray(v) && v.length > 0) return drawVector(v, path, drawing)
    if (U.isStruct(v) && isBoxed(v)) return drawStruct(v, path, drawing)
    if (U.structFnRoleOf(v) === 'constructor' && path !== '0') {
      return drawEmpty('empty struct', 'empty value', path, id)
    }
    if (U.isFunction(v)) return mkText('PROCEDURE')
    if (isRendered(v)) return render(v)
    // Text is not a stop for the Tab key: its box has already said it.
    return mkText(TextRenderer.render(v))
  }
  const drawing: Drawing = {
    id,
    draw: mkDraw(
      // What is drawn whole has been looked for already.
      (v, path) =>
        path === '0' || isRendered(v)
          ? undefined
          : HtmlRenderer.replace(v, { category: 'debug', program }),
      drawAt,
      mkText,
    ),
  }
  if (U.isNull(value)) {
    const box = mkDiv('scamper-null-box')
    box.tabIndex = 0
    label(box, 'null')
    return box
  }
  const whole = drawing.draw(value, '0')
  whole.tabIndex = 0
  return whole
}

/** The kind of value `v` is, as an environment row names it. */
function kindOf(v: L.Value): string {
  if (U.isNull(v)) return 'null'
  if (U.isVoid(v)) return 'void'
  if (U.isChar(v)) return 'character'
  if (U.isArray(v)) return 'vector'
  if (U.isList(v)) return 'list'
  if (U.isPair(v)) return 'pair'
  if (U.isFunction(v)) return 'procedure'
  if (U.isStruct(v)) return 'struct'
  if (U.isObj(v)) return 'map'
  return typeof v === 'object' ? 'value' : typeof v
}

/**
 * Draws a set of bindings, each as its name pointing to a drawing of its
 * value, between lines marking where the environment begins and ends.
 *
 * Ctrl+J and Ctrl+U jump to the next and previous of those stops, from
 * anywhere inside one, so a keyboard reader need not walk every box of a big
 * value to get past it.
 *
 * @param render as for {@link drawValue}.
 */
export function drawEnvironment(
  bindings: [string, L.Value][],
  render?: (v: L.Value) => HTMLElement,
): HTMLDivElement {
  const mainDiv = document.createElement('div')
  if (bindings.length === 0) return mainDiv

  /** A line marking one end of the environment. */
  const marker = (text: string) => {
    const div = document.createElement('div')
    label(div, text)
    div.textContent = '------------------------------~'
    div.tabIndex = 0
    return div
  }

  const begin = marker('Begin environment')
  const values = bindings.map(([id, value]) => {
    const name = mkDiv('scamper-binding-name', `${id} → `)

    // A group, so that its label is read on landing anywhere inside it.
    const row = mkDiv('scamper-binding')
    row.setAttribute('role', 'group')
    label(row, `${id} points to ${kindOf(value)}`)
    const drawing = drawValue(value, render)
    row.append(name, drawing)
    mainDiv.appendChild(row)
    return drawing
  })
  const end = marker('End environment')
  mainDiv.prepend(begin)
  mainDiv.appendChild(end)

  const stops = [begin, ...values, end]
  mainDiv.addEventListener('keydown', (event) => {
    if (!event.ctrlKey || (event.key !== 'j' && event.key !== 'u')) return
    // Ctrl+J and Ctrl+U are the browser's downloads and page source.
    event.preventDefault()
    const at = stops.findIndex((stop) => stop.contains(document.activeElement))
    stops.at(event.key === 'j' ? at + 1 : Math.max(at - 1, 0))?.focus()
  })
  return mainDiv
}
