import { EditorView } from '@codemirror/view'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { userEvent } from 'vitest/browser'
import { applyAwarenessUpdate, Awareness, encodeAwarenessUpdate } from 'y-protocols/awareness'
import * as Y from 'yjs'

import { mkFreshEditorState } from '../../../src/app/web/codemirror/codemirror'
import { modeFor } from '../../../src/app/web/codemirror/modes'
import type { Person } from '../../../src/live/person'
import { textIn } from '../../../src/live/text'
import { query } from '../../dom'

// The name at everyone else's cursor (#903). When it is there is up to CSS, which jsdom
// does not have.

const ADA: Person = { id: 'ada', name: 'Ada', color: 'rgb(160, 0, 0)', colorLight: 'rgb(255, 0, 0)' }
const GRACE: Person = { ...ADA, id: 'grace', name: 'Grace', color: 'rgb(0, 0, 160)' }

/** A page with the file open, whose edits and cursor the others are told of. */
class Page {
  static all: Page[] = []
  readonly document = new Y.Doc()
  readonly awareness = new Awareness(this.document)
  readonly view: EditorView

  constructor(user: Person) {
    for (const { document } of Page.all) {
      Y.applyUpdate(this.document, Y.encodeStateAsUpdate(document))
    }
    this.awareness.setLocalStateField('user', user)
    const text = textIn(this.document)
    this.view = new EditorView({
      state: mkFreshEditorState(text, {
        dirtyAction: () => undefined,
        isReadOnly: false,
        mode: modeFor('notes.txt'),
      }, this.awareness),
      parent: document.body,
    })
    this.document.on('update', (update: Uint8Array, origin: unknown) => {
      for (const page of this.others(origin)) Y.applyUpdate(page.document, update, 'elsewhere')
    })
    this.awareness.on('update', (_: unknown, origin: unknown) => {
      const update = encodeAwarenessUpdate(this.awareness, [this.awareness.clientID])
      for (const page of this.others(origin)) applyAwarenessUpdate(page.awareness, update, 'elsewhere')
    })
    Page.all.push(this)
  }

  private others(origin: unknown) {
    return origin === 'elsewhere' ? [] : Page.all.filter((page) => page !== this)
  }

  /** Puts the cursor there, as a click does. */
  select(anchor: number, head = anchor) {
    this.view.focus()
    this.view.dispatch({ selection: { anchor, head } })
  }

  /** @returns the flag of the person called `name` */
  flag(name: string): HTMLElement {
    const flags = [...this.view.dom.querySelectorAll<HTMLElement>('.cm-ySelectionInfo')]
    const flag = flags.find(({ textContent }) => textContent === name)
    if (flag === undefined) throw new Error(`${name} has no flag`)
    return flag
  }

  isUp(name: string): boolean {
    const { opacity, visibility } = getComputedStyle(this.flag(name))
    // Both, or a screen reader would still read it.
    expect(visibility).toBe(opacity === '0' ? 'hidden' : 'visible')
    return opacity === '1'
  }
}

/** Has the flag of `name` been up for as long as it stays so. */
async function rest(page: Page, name: string) {
  for (const animation of page.flag(name).getAnimations()) animation.finish()
  await vi.waitFor(() => { expect(page.isUp(name)).toBe(false) })
}

let here: Page
let ada: Page

beforeEach(() => {
  here = new Page({ ...GRACE, id: 'here', name: 'Here' })
  textIn(here.document).insert(0, 'one\ntwo\nthree')
  ada = new Page(ADA)
})

afterEach(() => {
  for (const { view, awareness } of Page.all) {
    view.destroy()
    awareness.destroy()
  }
  Page.all = []
})

test('someone else\'s cursor has their name and color, and one\'s own has none', async () => {
  ada.select(5)
  await vi.waitFor(() => { expect(here.isUp('Ada')).toBe(true) })
  expect(getComputedStyle(here.flag('Ada')).backgroundColor).toBe(ADA.color)
  const line = here.flag('Ada').closest('.cm-line')
  expect(line).toBe(here.view.dom.querySelectorAll('.cm-line')[1])
  here.select(1)
  expect(() => here.flag('Here')).toThrow('has no flag')
})

test('what they have selected is in their color', async () => {
  ada.select(4, 7)
  await vi.waitFor(() => {
    const selected = query(here.view.dom, '.cm-ySelection')
    expect(selected.textContent).toBe('two')
    expect(getComputedStyle(selected).backgroundColor).toBe(ADA.colorLight)
  })
})

test('the flag goes down after a while, and up when its owner moves or types', async () => {
  ada.select(5)
  await vi.waitFor(() => { expect(here.isUp('Ada')).toBe(true) })
  await rest(here, 'Ada')
  ada.select(6)
  await vi.waitFor(() => { expect(here.isUp('Ada')).toBe(true) })

  await rest(here, 'Ada')
  ada.view.focus()
  await userEvent.keyboard('x')
  await vi.waitFor(() => { expect(here.isUp('Ada')).toBe(true) })
  expect(here.view.state.doc.toString()).toBe('one\ntwxo\nthree')
})

test('it stays up for as long as its owner goes on', async () => {
  ada.select(5)
  await vi.waitFor(() => { expect(here.isUp('Ada')).toBe(true) })
  const [animation] = here.flag('Ada').getAnimations()
  animation.currentTime = 2900
  ada.view.focus()
  await userEvent.keyboard('x')
  await vi.waitFor(() => { expect(animation.currentTime).toBeLessThan(2900) })
})

test('it stays down when anyone else does something', async () => {
  const grace = new Page(GRACE)
  ada.select(5)
  await vi.waitFor(() => { expect(here.isUp('Ada')).toBe(true) })
  await rest(here, 'Ada')
  grace.select(9)
  await vi.waitFor(() => { expect(here.isUp('Grace')).toBe(true) })
  here.select(2)
  here.view.dispatch({ changes: { from: 0, insert: 'x' } })
  expect(here.isUp('Ada')).toBe(false)
})

test('on the first line it is below, where there is room', async () => {
  ada.select(1)
  await vi.waitFor(() => { expect(here.isUp('Ada')).toBe(true) })
  const top = () => here.flag('Ada').getBoundingClientRect().top
  const line = (n: number) => here.view.dom.querySelectorAll('.cm-line')[n].getBoundingClientRect()
  expect(top()).toBeGreaterThanOrEqual(line(0).bottom - 4)
  ada.select(9)
  await vi.waitFor(() => { expect(top()).toBeLessThan(line(2).top) })
})
