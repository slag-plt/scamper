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
 * A note for whoever picks this up: bringing the branch up to date with main
 * (November 2026) left out the experiments nothing called. They are for the
 * renderer that will let a student choose a visualization, and all are at
 * commit a99675e (`git show a99675e:<path>`):
 * + src/lpm/renderers/vue/components/ListDrawer.vue and DrawStrategy in
 *   src/lpm/renderers/vue.ts, a list drawn in text, `[ 1 ][ ―]―▶`;
 * + DrawStart in src/lpm/trace.ts, src/lpm/DrawStartRenderer.vue and
 *   src/lpm/renderers/vue/DrawValueRenderer.vue;
 * + the stack visualizer at the end of Thread.draw() in src/lpm/thread.ts,
 *   which drew the current frame's top value while stepping.
 */
import * as L from '../lang'
import * as U from '../util'
import TextRenderer from './text'
import './draw.css'

/** A value drawn as text in its box rather than as boxes of its own. */
type Atom = string | number | boolean

function isAtom(v: L.Value): v is Atom {
  return (
    typeof v === 'string' || typeof v === 'number' || typeof v === 'boolean'
  )
}

/** How an atom or null is written in a drawing: a string in quotes, the rest as is. */
function atomText(v: Atom | null): string {
  return typeof v === 'string' ? `"${v}"` : String(v)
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
  if (U.isArray(v)) return kind('vector')
  if (U.isString(v)) return `a string ${v}`
  if (U.isStruct(v)) return kind('struct')
  if (U.isVoid(v)) return 'void'
  // A constructor where its struct belongs: a leaf of a tree, in a student's
  // eyes, so it is drawn as one (see drawStructHTML).
  if (U.structFnRoleOf(v) === 'constructor') return 'an empty struct'
  if (U.isFunction(v)) return 'a procedure'
  return isAtom(v) ? String(v) : TextRenderer.render(v)
}

/**
 * Draws `v` if it holds other values, which every container draws the same
 * way; an atom, null or anything else is left to the container to show.
 */
function drawNested(
  v: L.Value,
  ancestor: string,
  imgID: number,
): HTMLDivElement | undefined {
  if (U.isNull(v)) return undefined
  if (U.isList(v)) return drawListHTML(v, ancestor, imgID)
  if (U.isPair(v)) return drawPairHTML(v, ancestor, imgID)
  if (U.isArray(v)) return drawVectorHTML(v, ancestor, imgID)
  if (U.isStruct(v)) return drawStructHTML(v, ancestor, imgID)
  return undefined
}

function vectorHeight(vec: L.Vector, index = 0): number {
  let height = 1
  for (let i = index; i < vec.length; i++) {
    const e = vec[i]
    if (isAtom(e)) {
      height = height + 1
    } else if (U.isList(e)) {
      height = height + listHeight(e) + 1
    } else if (U.isPair(e)) {
      height = height + pairHeight(e)
    } else if (U.isArray(e)) {
      height = height + vectorHeight(e, 0)
    } else if (U.isStruct(e)) {
      height = height + structHeight(e) + 2
    }
  }
  return height + 3
}

/**
 * Draws a vector as a row of numbered boxes, each with an arrow down to the
 * value it holds.
 *
 * @param ancestor the path to this vector, and `imgID` the drawing it is part
 *        of; both are for the recursion, so a caller drawing a value of its
 *        own leaves them out.
 */
export function drawVectorHTML(
  vector: L.Vector,
  ancestor = '0',
  imgID: number = Math.random(),
): HTMLDivElement {
  // Container for html elements
  const div = document.createElement('div')
  div.ariaLabel = 'object type vector'
  div.tabIndex = 0
  div.style.position = 'relative'

  // loops through the vector, making the visualization pieces for each element
  vector.forEach((e: L.Value, i: number) => {
    // container for all the html elements for one vector element
    const col = document.createElement('div')
    col.className = 'vector-style'
    if (i > 0) {
      col.style.marginLeft = '-3px'
      col.style.position = 'absolute'
    }
    col.style.left = `${30 * i}px`

    // creates the box elements of the vector
    const box = document.createElement('div')
    const index = document.createElement('div')
    index.className = 'index-box'
    index.textContent = String(i)
    index.setAttribute('aria-hidden', 'true')
    col.appendChild(index)
    box.className = 'vector-box'
    box.tabIndex = 0
    box.id = `${imgID}:${ancestor}:${i} val`
    box.addEventListener('keydown', (event) => {
      if (keyHandler(event.key, box, 'vector')) event.preventDefault()
    })
    label(box, `vector index ${i} contains ${describe(e, 'vector')}`)
    col.appendChild(box)

    // creates the arrow element for the vector
    for (let j = 0; j < vectorHeight(vector, i + 1) - 3; j++) {
      const arrow = document.createElement('div')
      arrow.className = 'vec-arrow'
      col.appendChild(arrow)
    }
    const val = document.createElement('div')
    val.className = 'down-arrow-box'
    val.textContent = '  ▽'
    val.setAttribute('aria-hidden', 'true')
    col.appendChild(val)

    // creates the box containing the value in the element
    if (U.isNull(e) || isAtom(e)) {
      const val2 = document.createElement('div')
      val2.className = 'val-box'
      val2.textContent = atomText(e)
      col.appendChild(val2)
    } else {
      const nested = drawNested(e, `${ancestor}:${i}`, imgID)
      if (nested) col.appendChild(nested)
    }

    div.appendChild(col)
  })
  return div
}

function listHeight(list: L.List): number {
  if (list === null) {
    return 1
  }
  let height = 0
  const head = list.head
  if (list.tail === null) {
    if (isAtom(head)) {
      height = height + 2
    } else if (U.isList(head)) {
      height = height + listHeight(head) + 1
    } else if (U.isPair(head)) {
      height = height + pairHeight(head)
    } else if (U.isArray(head)) {
      height = height + vectorHeight(head)
    } else if (U.isStruct(head)) {
      height = height + structHeight(head) + 3
    }
  } else {
    if (isAtom(head)) {
      height = height + listHeight(list.tail) + 1
    } else if (U.isList(head)) {
      height = height + listHeight(head) + listHeight(list.tail)
    } else if (U.isPair(head)) {
      height = height + pairHeight(head) + listHeight(list.tail)
    } else if (U.isArray(head)) {
      height = height + vectorHeight(head) - 1 + listHeight(list.tail)
    } else if (U.isStruct(head)) {
      height = height + structHeight(head) + listHeight(list.tail) + 3
    }
  }
  return height + 1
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

/**
 * Draws a list as a chain of cells, each a box for its element and a box
 * pointing to the next cell, the last pointing to null.
 *
 * @param ancestor the path to this list, and `imgID` the drawing it is part
 *        of; both are for the recursion, so a caller drawing a value of its
 *        own leaves them out.
 */
export function drawListHTML(
  list: L.List,
  ancestor = '0',
  imgID: number = Math.random(),
): HTMLDivElement {
  // declares overall html object to be appended to page
  const div = document.createElement('div')
  div.ariaDescription = 'object type list'
  div.tabIndex = 0
  div.style.position = 'relative'

  // loops through the list creating pairs and arrows for each element
  for (let cell = list, i = 0; cell !== null; cell = cell.tail, i++) {
    const isLast = cell.tail === null
    // creates the container for the individual list element and the sub
    // element that contains the list pair
    const col = document.createElement('div')
    col.className = 'vector-style'
    if (i > 0) col.style.position = 'absolute'
    col.style.left = `${105 * i}px`
    const top = document.createElement('div')
    top.className = 'list-style'

    // creates the list pair elements
    for (let j = 0; j < 2; j++) {
      const box = document.createElement('div')
      box.tabIndex = 0
      box.addEventListener('keydown', (event) => {
        if (keyHandler(event.key, box, 'list')) event.preventDefault()
      })
      if (j === 0) {
        box.id = `${imgID}:${ancestor}:${i} val`
        label(
          box,
          `list pair ${i}, first element contains ${describe(cell.head, 'list')}`,
        )
      } else {
        box.id = `${imgID}:${ancestor}:${i} next`
        box.style.marginLeft = '-2px'
        label(box, `list pair ${i}, second element contains a list pair`)
      }
      if (isLast && j === 1) {
        box.className = 'null-box'
        box.style.marginLeft = '-2px'
        label(box, `list pair ${i}, second element contains null`)
      } else {
        box.className = 'list-box'
      }
      top.appendChild(box)
    }

    // creates the arrow pointing to the next list element, if there is one
    if (!isLast) {
      const nextArrow = document.createElement('div')
      nextArrow.className = 'list-arrow'
      const arrowHead = document.createElement('div')
      arrowHead.className = 'arrow-box'
      arrowHead.textContent = '▶'
      top.appendChild(nextArrow)
      top.appendChild(arrowHead)
    }
    col.appendChild(top)

    // creates the arrow pointing to the contained element
    const arrows = isLast ? 1 : listHeight(cell.tail)
    for (let j = 0; j < arrows; j++) {
      const arrow = document.createElement('div')
      arrow.className = 'list-arrow-down'
      col.appendChild(arrow)
    }

    // creates the container for the value contained in the first element of a
    // list pair
    const el = cell.head
    const val = document.createElement('div')
    val.className = 'val-box'
    val.textContent = '▼'
    col.appendChild(val)
    const val2 = document.createElement('div')
    val2.className = 'val-box'
    if (U.isNull(el) || isAtom(el)) {
      val2.textContent = atomText(el)
      col.appendChild(val2)
    } else {
      const nested = drawNested(el, `${ancestor}:${i}`, imgID)
      if (nested) col.appendChild(nested)
    }

    div.appendChild(col)
  }
  return div
}

function pairHeight(pair: L.Pair) {
  let height = 3
  const fst = pair.fst
  const snd = pair.snd

  // height of pair.snd
  if (isAtom(snd)) {
    height = height + 1
  } else if (U.isList(snd)) {
    height = height + listHeight(snd) + 1
  } else if (U.isPair(snd)) {
    height = height + pairHeight(snd)
  } else if (U.isArray(snd)) {
    height = height + vectorHeight(snd)
  } else if (U.isStruct(snd)) {
    height = height + structHeight(snd)
  }

  // height of pair.fst
  if (isAtom(fst)) {
    height = height + 1
  } else if (U.isList(fst)) {
    height = height + listHeight(fst) + 1
  } else if (U.isPair(fst)) {
    height = height + pairHeight(fst)
  } else if (U.isArray(fst)) {
    height = height + vectorHeight(fst)
  } else if (U.isStruct(fst)) {
    height = height + structHeight(fst)
  }

  return height
}

/**
 * Draws a pair that is not a list as two boxes side by side, each with an
 * arrow down to its half.
 *
 * @param ancestor the path to this pair, and `imgID` the drawing it is part
 *        of; both are for the recursion, so a caller drawing a value of its
 *        own leaves them out.
 */
export function drawPairHTML(
  pair: L.Pair,
  ancestor = '0',
  imgID: number = Math.random(),
): HTMLDivElement {
  // Container for html elements
  const div = document.createElement('div')
  div.ariaLabel = 'object type pair'
  div.tabIndex = 0
  div.style.position = 'relative'

  // loops through the pair, making the visualization pieces for each element
  for (let k = 0; k < 2; k++) {
    const e = k === 0 ? pair.fst : pair.snd
    // container for all the html elements for one pair element
    const col = document.createElement('div')
    col.className = 'vector-style'
    if (k > 0) col.style.position = 'absolute'
    col.style.left = `${30 * k}px`

    // creates the elements for the box elements of the pair
    const box = document.createElement('div')
    box.className = 'vector-box'
    box.id = `${imgID}:${ancestor}:${k} val`
    box.tabIndex = 0
    box.addEventListener('keydown', (event) => {
      if (keyHandler(event.key, box, 'vector')) event.preventDefault()
    })
    label(box, `non-list pair element ${k + 1} contains ${describe(e, 'pair')}`)
    col.appendChild(box)

    // the first half's arrow runs past the second half's drawing
    const snd = pair.snd
    let height = 1
    if (k === 0) {
      if (isAtom(snd)) {
        height = height + 1
      } else if (U.isList(snd)) {
        height = height + listHeight(snd) + 1
      } else if (U.isPair(snd)) {
        height = height + pairHeight(snd)
      } else if (U.isArray(snd)) {
        height = height + vectorHeight(snd)
      } else if (U.isStruct(snd)) {
        height = height + structHeight(snd)
      } else {
        height = height + 1
      }
    }

    // creates the arrow element for the pair
    for (let j = 0; j < height; j++) {
      const arrow = document.createElement('div')
      arrow.className = 'list-arrow-down'
      col.appendChild(arrow)
    }

    const val = document.createElement('div')
    val.className = 'val-box'
    val.textContent = '▼\n'
    if (k === 1) {
      col.style.marginLeft = '-2px'
    }
    col.appendChild(val)
    const val2 = document.createElement('div')
    val2.className = 'val-box'
    // creates the box containing the value in the element
    if (U.isNull(e) || isAtom(e)) {
      val2.textContent = atomText(e)
      col.appendChild(val2)
    } else {
      const nested = drawNested(e, `${ancestor}:${k}`, imgID)
      if (nested) col.appendChild(nested)
    }
    div.appendChild(col)
  }
  return div
}

function structHeight(struct: L.Struct): number {
  let height = 1
  for (const field of U.getFieldsOfStruct(struct)) {
    const v = struct[field]
    if (isAtom(v)) {
      height = height + 4
    } else if (U.isList(v)) {
      height = height + listHeight(v)
    } else if (U.isPair(v)) {
      height = height + pairHeight(v)
    } else if (U.isArray(v)) {
      height = height + vectorHeight(v)
    } else if (U.isStruct(v)) {
      height = height + structHeight(v)
    } else {
      height = height + 3
    }
  }
  return height
}

/**
 * Draws a struct as a column of boxes named for its fields, each with an
 * arrow right to the value it holds.
 *
 * @param ancestor the path to this struct, and `imgID` the drawing it is part
 *        of; both are for the recursion, so a caller drawing a value of its
 *        own leaves them out.
 */
export function drawStructHTML(
  struct: L.Struct,
  ancestor = '0',
  imgID: number = Math.random(),
): HTMLDivElement {
  const div = document.createElement('div')
  div.tabIndex = 0
  const col = document.createElement('div')

  const fields = U.getFieldsOfStruct(struct)
  fields.forEach((field, i) => {
    const isLast = i === fields.length - 1
    const row = document.createElement('div')
    row.style.left = '30px'
    row.style.display = 'flex'
    row.style.flexDirection = 'row'

    if (!isLast) {
      const line = document.createElement('div')
      line.className = 'struct-line'
      row.appendChild(line)
    }

    const t = struct[field]
    const box = document.createElement('div')
    box.id = `${imgID}:${ancestor}:${i} val`
    box.className = isLast ? 'struct-box struct-box-last' : 'struct-box'
    box.tabIndex = 0
    label(box, `struct ${field} contains ${describe(t, 'struct')}`)
    box.textContent = field
    row.appendChild(box)

    const nextArrow = document.createElement('div')
    nextArrow.className = 'list-arrow'
    const arrowHead = document.createElement('div')
    arrowHead.className = 'arrow-box'
    arrowHead.textContent = '▶'
    const miniDiv = document.createElement('div')
    miniDiv.className = 'list-style'
    miniDiv.appendChild(nextArrow)
    miniDiv.appendChild(arrowHead)
    row.appendChild(miniDiv)

    let HTMLVal = document.createElement('div') // div to hold element to be drawn
    let tHeight = 0
    if (U.isNull(t) || isAtom(t)) {
      const val2 = document.createElement('div')
      val2.className = 'val-box'
      val2.textContent = atomText(t)
      val2.style.paddingTop = '5px'
      val2.style.whiteSpace = 'noWrap'
      HTMLVal = val2
      tHeight = 50
    } else if (U.isList(t)) {
      HTMLVal = drawListHTML(t, `${ancestor}:${i}`, imgID)
      tHeight = listHeight(t) + 50
    } else if (U.isPair(t)) {
      HTMLVal = drawPairHTML(t, `${ancestor}:${i}`, imgID)
      tHeight = pairHeight(t) + 50
    } else if (U.isArray(t)) {
      HTMLVal = drawVectorHTML(t, `${ancestor}:${i}`, imgID)
      tHeight = vectorHeight(t) + 50
    } else if (U.isStruct(t)) {
      HTMLVal = drawStructHTML(t, `${ancestor}:${i}`, imgID)
      tHeight = structHeight(t) + 50
    } else if (U.structFnRoleOf(t) === 'constructor') {
      // leaf node, a child of the field so that right and left reach it
      const leaf = document.createElement('div')
      leaf.className = 'struct-box'
      leaf.tabIndex = 0
      label(leaf, 'empty value')
      leaf.id = `${imgID}:${ancestor}:${i}:0 val`
      leaf.textContent = 'empty struct'
      leaf.addEventListener('keydown', (event) => {
        if (keyHandler(event.key, leaf, 'struct')) event.preventDefault()
      })
      HTMLVal = leaf
      tHeight = 50
    }
    box.style.marginBottom = `${tHeight}px`
    box.addEventListener('keydown', (event) => {
      if (keyHandler(event.key, box, 'struct')) event.preventDefault()
    })

    row.appendChild(HTMLVal)
    col.appendChild(row)
  })

  div.appendChild(col)
  return div
}

/** The kind of value `v` is, as an environment row names it. */
function kindOf(v: L.Value): string {
  if (U.isNull(v)) return 'null'
  if (isAtom(v)) return typeof v
  if (U.isArray(v)) return 'vector'
  if (U.isList(v)) return 'list'
  if (U.isPair(v)) return 'pair'
  if (U.isFunction(v)) return 'procedure'
  if (U.isStruct(v)) return 'struct'
  return U.isVoid(v) ? 'void' : U.isChar(v) ? 'character' : U.isObj(v) ? 'map' : 'value'
}

/**
 * Draws any value: a list, pair, vector or struct as boxes and pointers, null
 * as a crossed-out box, and anything else as its text. What a caller with a
 * value of its own wants, the Environment panel among them.
 */
export function drawValueHTML(value: L.Value): HTMLElement {
  if (U.isNull(value)) {
    const box = document.createElement('div')
    box.className = 'null-box'
    box.style.marginBottom = '5px'
    box.tabIndex = 0
    label(box, 'null')
    return box
  }
  const drawing = drawNested(value, '0', Math.random())
  if (drawing) return drawing
  const text = document.createElement('div')
  text.tabIndex = 0
  text.textContent = isAtom(value)
    ? atomText(value)
    : U.isFunction(value)
      ? 'PROCEDURE'
      : TextRenderer.render(value)
  return text
}

/**
 * Draws a set of bindings, each as its name pointing to a drawing of its
 * value, between lines marking where the environment begins and ends.
 *
 * Ctrl+J and Ctrl+U jump to the next and previous of those stops, from
 * anywhere inside one, so a keyboard reader need not walk every box of a big
 * value to get past it.
 */
export function drawEnvironment(bindings: [string, L.Value][]): HTMLDivElement {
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
    // make mini div for name and arrow
    const miniDiv = document.createElement('div')
    miniDiv.textContent = `${id} → `
    miniDiv.style.whiteSpace = 'nowrap'

    // A group, so that its label is read on landing anywhere inside it.
    const row = document.createElement('div')
    row.setAttribute('role', 'group')
    label(row, `${id} points to ${kindOf(value)}`)
    row.style.display = 'flex'
    // make more space in between entries
    row.style.marginBottom = '16px'
    const drawing = drawValueHTML(value)
    row.append(miniDiv, drawing)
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
