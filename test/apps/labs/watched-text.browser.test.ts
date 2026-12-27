import { enableAutoUnmount, mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { userEvent } from 'vitest/browser'
import { defineComponent, h, ref, shallowRef } from 'vue'
import * as Y from 'yjs'

import WatchedText from '../../../src/app/labs/WatchedText.vue'
import { textIn } from '../../../src/live/text'
import { query } from '../../dom'

// Thirty tiles that each scroll to where their students type (#904), on a page that must
// not move by itself. jsdom lays nothing out, so this needs a browser.

enableAutoUnmount(afterEach)

const LINES = Array.from({ length: 200 }, (_, i) => `(define line-${i} ${'x'.repeat(i)})`)

let texts: Y.Text[]
/** Where each was edited last. */
let places: { value: string | null }[]

beforeEach(async () => {
  document.body.innerHTML = '<button id="before">Before</button><div id="page"></div>' +
    '<button id="after">After</button>'
  texts = Array.from({ length: 30 }, () => {
    const text = textIn(new Y.Doc())
    text.insert(0, LINES.join('\n'))
    return text
  })
  places = texts.map(() => shallowRef(null))
  mount(defineComponent(() => () => texts.map((text, i) => h(WatchedText, {
    file: { text, name: ref('a.scm') },
    place: places[i].value,
    style: 'width: 300px; height: 176px; margin-bottom: 10px',
  }))), { attachTo: query(document, '#page') })
  window.scrollTo(0, 0)
  await laidOut()
})

/** Waits until the browser has drawn everything. */
const laidOut = async () => {
  for (let i = 0; i < 3; i++) await new Promise((resolve) => requestAnimationFrame(resolve))
}

const tiles = () => [...document.querySelectorAll<HTMLElement>('.watched')]

/** Has the students of the tile `i` type something into a line, at its end or start. */
function typeInto(i: number, line: number, at: 'start' | 'end' = 'end') {
  const before = texts[i].toJSON().split('\n').slice(0, line).join('\n').length + 1
  const index = at === 'start' ? before : before + LINES[line].length
  texts[i].insert(index, 'NEW')
  places[i].value = JSON.stringify(Y.createRelativePositionFromTypeIndex(texts[i], index + 3))
}

/** @returns by how much the middle of the marked line is off the middle of the tile */
function offCentre(tile: HTMLElement) {
  const [outer, line] = [tile, query(tile, '.cm-last-edit')].map((e) => e.getBoundingClientRect())
  return Math.abs(line.top + line.height / 2 - (outer.top + outer.height / 2))
}

test('each tile goes to where its students type, and the page stays where it is', async () => {
  for (const line of [100, 60, 140]) {
    window.scrollTo(0, 1000)
    await laidOut()
    const moves: number[] = []
    const note = () => moves.push(window.scrollY)
    document.addEventListener('scroll', note)
    for (let i = 0; i < 30; i++) typeInto(i, line + i)
    await laidOut()
    document.removeEventListener('scroll', note)
    expect([window.scrollY, moves]).toEqual([1000, []])

    // Also those that are out of sight, which draw only once someone scrolls to them.
    for (const [i, tile] of tiles().entries()) {
      tile.scrollIntoView()
      await laidOut()
      expect(query(tile, '.cm-last-edit').textContent).toBe(`${LINES[line + i]}NEW`)
      expect(offCentre(tile)).toBeLessThan(2)
    }
  }
})

test('the end of a long line is in sight, and the start of a short one', async () => {
  const [tile] = tiles()
  const isInSight = (offset: number) => {
    const range = document.createRange()
    const line = query(tile, '.cm-last-edit')
    const walker = document.createTreeWalker(line, NodeFilter.SHOW_TEXT)
    let left = offset < 0 ? line.textContent.length + offset : offset
    let node = walker.nextNode()
    while (node !== null && left >= (node.textContent?.length ?? 0)) {
      left -= node.textContent?.length ?? 0
      node = walker.nextNode()
    }
    if (node === null) throw new Error('The line is shorter than that')
    range.setStart(node, left)
    range.setEnd(node, left + 1)
    const [box, inner] = [tile, range].map((each) => each.getBoundingClientRect())
    return inner.left >= box.left && inner.right <= box.right
  }
  typeInto(0, 150)
  await laidOut()
  expect([isInSight(0), isInSight(-1)]).toEqual([false, true])
  // From there to another one.
  typeInto(0, 190)
  await laidOut()
  expect([isInSight(0), isInSight(-1)]).toEqual([false, true])
  typeInto(0, 3)
  await laidOut()
  expect([isInSight(0), isInSight(-1)]).toEqual([true, true])
})

test('what is typed is shown a second later, all at once', async () => {
  const [tile] = tiles()
  const first = () => query(tile, '.cm-line').textContent
  texts[0].insert(0, 'a')
  await laidOut()
  texts[0].insert(1, 'b')
  expect(first()).toBe(LINES[0])
  await expect.poll(first, { timeout: 2000 }).toBe(`ab${LINES[0]}`)
})

test('it does not wait until nobody types', async () => {
  const [tile] = tiles()
  let isShown = false
  for (let i = 0; i < 15 && !isShown; i++) {
    texts[0].insert(0, 'a')
    await new Promise((resolve) => setTimeout(resolve, 100))
    isShown = query(tile, '.cm-line').textContent.startsWith('aaaaa')
  }
  expect(isShown).toBe(true)
})

test('no tile takes the focus, or is read out', async () => {
  query(document, '#before').focus()
  await userEvent.tab()
  expect(document.activeElement?.id).toBe('after')
  expect(tiles().every((tile) => tile.inert)).toBe(true)
})
