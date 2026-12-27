import { enableAutoUnmount, mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { page, userEvent } from 'vitest/browser'
import { defineComponent, h, ref } from 'vue'
import { applyAwarenessUpdate, Awareness, encodeAwarenessUpdate } from 'y-protocols/awareness'
import * as Y from 'yjs'

import LabPreview from '../../../src/app/labs/LabPreview.vue'
import type { LabChannel } from '../../../src/app/labs/use-watched-file'
import PreviewedText from '../../../src/app/shared/PreviewedText.vue'
import type { Group } from '../../../src/fs/labs'
import { textIn } from '../../../src/live/text'
import { query } from '../../dom'

// Where the preview of a group's work (#904) scrolls to, and where the focus goes. jsdom
// lays nothing out, and has no dialogs.

enableAutoUnmount(afterEach)

beforeEach(async () => {
  await page.viewport(1200, 800)
  document.body.innerHTML = '<button id="opener">Open</button><div id="page"></div>'
})

afterEach(() => { vi.unstubAllGlobals() })

const laidOut = async () => {
  for (let i = 0; i < 3; i++) await new Promise((resolve) => requestAnimationFrame(resolve))
}

const LINES = Array.from({ length: 300 }, (_, i) => `(define line-${i} ${i})`)

test('it begins at the last edit, and stays where one scrolls to', async () => {
  const text = textIn(new Y.Doc())
  const awareness = new Awareness(new Y.Doc())
  const bens = new Awareness(new Y.Doc())
  text.insert(0, LINES.join('\n'))
  const indexOf = (line: number) => text.toJSON().indexOf(`line-${line} `)
  mount(PreviewedText, {
    attachTo: query(document, '#page'),
    props: {
      file: { text, name: ref('a.scm'), people: ref([]), awareness },
      place: JSON.stringify(Y.createRelativePositionFromTypeIndex(text, indexOf(150))),
    },
    attrs: { style: 'width: 500px; height: 300px' },
  })
  await laidOut()
  const box = query(document, '.previewed').getBoundingClientRect()
  /** @returns how far below the top of the box a line is, if it is drawn */
  const topOf = (line: number) => {
    const shown = [...document.querySelectorAll('.cm-line')]
      .find(({ textContent }) => textContent.includes(`line-${line} `))
    return shown && shown.getBoundingClientRect().top - box.top
  }
  expect(topOf(150)).toBeGreaterThan(120)
  expect(topOf(150)).toBeLessThan(160)

  const scroller = query(document, '.cm-scroller')
  scroller.scrollTop -= 1000
  scroller.dispatchEvent(new Event('scroll'))
  await laidOut()
  const line = LINES.findIndex((_, i) => (topOf(i) ?? -1) > 50)
  const before = topOf(line)
  expect(line).toBeLessThan(120)
  // Above it, below it, and where the last edit was.
  for (const other of [10, 200, 150]) {
    text.insert(indexOf(other), 'new\nnew\n')
    // Before the page is drawn, whoever typed says that they did.
    bens.setLocalState({ user: { id: 'ben', name: 'Ben' }, edits: other })
    applyAwarenessUpdate(awareness, encodeAwarenessUpdate(bens, [bens.clientID]), null)
    await laidOut()
    expect(Math.abs((topOf(line) ?? 0) - (before ?? 0))).toBeLessThan(2)
  }

  expect(document.querySelectorAll('.cm-lineNumbers').length).toBe(1)

  // Further than what is drawn, which the browser's own keys cannot go.
  query(document, '.cm-content').focus()
  await userEvent.keyboard('{Control>}{End}{/Control}')
  await laidOut()
  expect(topOf(299)).toBeLessThan(300)
})

test('without a place to begin, the page around it stays where it is', async () => {
  const text = textIn(new Y.Doc())
  text.insert(0, LINES.join('\n'))
  mount(PreviewedText, {
    attachTo: query(document, '#page'),
    props: { file: { text, name: ref('a.scm'), awareness: null }, place: null },
    attrs: { style: 'height: 300px; margin: 600px 0' },
  })
  await laidOut()
  expect(document.querySelector('.cm-line')?.textContent).toBe(LINES[0])
  expect(window.scrollY).toBe(0)
})

/**
 * Opens the preview of a group with those files, as the button does.
 * @param answering resolves once the server answers
 */
async function openPreview(files: Record<string, string>, answering = Promise.resolve()) {
  vi.stubGlobal('fetch', async (input: string) => {
    const name = /\/files\/(.+)$/.exec(input)?.[1]
    await answering
    return (name === undefined
      ? Response.json({ files: Object.keys(files).map((file) => ({ name: file, preview: null })) })
      : new Response(files[decodeURIComponent(name)]))
  })
  const group: Group = {
    id: 'one',
    people: ['Ben', 'Cleo', 'Dan'].map((name) =>
      ({ id: name, name, email: `${name}.of.the.class@example.edu` })),
    startedAt: new Date().toISOString(),
    editedAt: null, file: null, place: null, doc: null,
  }
  // Only what it uses where files are not live.
  const channel = { serverUrl: '/api/v1' } as Partial<LabChannel> as LabChannel
  const isShown = ref(false)
  mount(defineComponent(() => () => isShown.value
    ? h(LabPreview, {
      labName: 'Lab 3', group, now: new Date(), isLive: false, isStale: false,
      channel,
      onClose: () => { isShown.value = false },
    })
    : null), { attachTo: query(document, '#page') })
  const opener = query(document, '#opener')
  opener.onclick = () => { isShown.value = true }
  opener.focus()
  await userEvent.keyboard('{Enter}')
  await expect.poll(() => document.querySelector('dialog')).not.toBeNull()
}

const isOpen = () =>
  expect.poll(() => document.querySelector('.cm-line')?.textContent).toBeDefined()

const focused = () => document.activeElement?.getAttribute('aria-label')

test('Enter twice does not open the project, and Tab is not taken back', async () => {
  for (const isAtClose of [false, true]) {
    let answer: () => void = () => undefined
    await openPreview({ 'a.scm': '1' }, new Promise((resolve) => { answer = resolve }))
    const link = query(document, 'dialog a')
    expect(link.getAttribute('target')).toBe('_blank')
    const followed = vi.fn((e: Event) => { e.preventDefault() })
    link.addEventListener('click', followed)
    await userEvent.keyboard('{Enter}')
    expect(followed).not.toHaveBeenCalled()
    if (isAtClose) for (let i = 0; i < 2; i++) await userEvent.tab()
    answer()
    await isOpen()
    await laidOut()
    expect(document.activeElement?.textContent).toBe(isAtClose ? 'Close' : '1')
    await userEvent.keyboard('{Escape}')
    await expect.poll(() => document.querySelector('dialog')).toBeNull()
  }
})

test('the focus is in its code, and goes back when it closes', async () => {
  await openPreview({ 'a.scm': '1\n2\n3', 'b.scm': 'other' })
  await expect.poll(focused).toBe('a.scm, only to look at')
  await userEvent.keyboard('{ArrowDown}x{Enter}{Backspace}')
  expect([...document.querySelectorAll('.cm-line')].map((line) => line.textContent))
    .toEqual(['1', '2', '3'])
  expect(query(document, '.cm-activeLine').textContent).toBe('2')
  // Out of the code again with the keyboard, which a text editor could hold on to.
  await userEvent.tab()
  expect(document.activeElement?.textContent).toBe('Open to Edit')
  await userEvent.tab({ shift: true })
  await userEvent.keyboard('{Escape}')
  await expect.poll(() => document.querySelector('dialog')).toBeNull()
  expect(document.activeElement?.id).toBe('opener')
})

test('the focus stays on the name of a file that one chooses', async () => {
  await openPreview({ 'b.scm': 'other', 'a.scm': '1' })
  await isOpen()
  await expect.poll(focused).toBe('a.scm, only to look at')
  expect([...document.querySelectorAll('.file')].map((file) => file.textContent))
    .toEqual(['a.scm', 'b.scm'])
  await page.getByRole('button', { name: 'b.scm' }).click()
  await expect.poll(() => document.querySelector('.cm-line')?.textContent).toBe('other')
  expect(document.activeElement?.textContent).toBe('b.scm')
})

test('it fits the window, with its files above the code in a narrow one', async () => {
  const long = LINES.map((line) => line.repeat(20)).join('\n')
  for (const [width, height, isNarrow] of [[1200, 800, false], [375, 667, true]] as const) {
    await page.viewport(width, height)
    await openPreview({ 'a.scm': long, 'b.scm': 'other' })
    await isOpen()
    await laidOut()
    const [dialog, files, code] = ['dialog', '.files', '.cm-editor'].map((which) =>
      query(document, which).getBoundingClientRect())
    expect([dialog.left >= 0, dialog.right <= width, dialog.bottom <= height])
      .toEqual([true, true, true])
    expect(code.right).toBeLessThanOrEqual(dialog.right)
    expect(code.height).toBeGreaterThan(150)
    expect(isNarrow ? files.bottom <= code.top : files.right <= code.left).toBe(true)
    const { scrollWidth, clientWidth } = query(document, 'dialog')
    expect(scrollWidth).toBe(clientWidth)
    await userEvent.keyboard('{Escape}')
    await expect.poll(() => document.querySelector('dialog')).toBeNull()
  }
})
