import { getByRole, waitFor } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { createApp } from 'vue'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import '../../src/app/web/index.css'
import '../../src/app/web/renderers'
import { required } from '../dom'
import { MockFileSystem } from '../stubs/mock-file-system'

// Each run scrolled the output back to its top, so with a longer program, what one was
// working on was gone after each pause in typing. And a screen reader said nothing of a run.

await initialize()

const LINES = 60
const program = (last: string) =>
  [...Array.from({ length: LINES }, (_, i) => `"value ${i.toString()}"`), last].join('\n')

let app: ReturnType<typeof createApp>

beforeEach(async () => {
  localStorage.clear()
  const fs = new MockFileSystem()
  await fs.saveFile('long.scm', program('"last"'))
  await fs.saveFile('other.scm', program('"other"'))
  FS.setBackend(FS.localBackend(fs))
  // As on the page, for the output to have a height that it scrolls in.
  document.body.innerHTML = '<div id="app"></div>'
  app = createApp(IdeApp)
  app.mount('#app')
  await waitFor(() => button('Open long.scm'))
  await open('long.scm')
})

afterEach(() => {
  app.unmount()
  document.body.innerHTML = ''
})

const button = (name: string | RegExp) => getByRole(document.body, 'button', { name })
const find = (selector: string) =>
  required(document.querySelector<HTMLElement>(selector), selector)
const output = () => find('.output-scroll')
const said = () => find('[aria-live="polite"].sr-only').textContent.trim()

async function open(name: string) {
  await userEvent.click(button(`Open ${name}`))
  await waitFor(() => { expect(said()).toBe(`Ran: ${(LINES + 1).toString()} results`) })
  await waitFor(() => { expect(output().scrollHeight).toBeGreaterThan(1000) })
}

const frames = async (count: number) => {
  for (let i = 0; i < count; i++) await new Promise(requestAnimationFrame)
}

/** Scrolls to where `text` is in the output. */
async function goTo(text: string) {
  for (let i = 0; i < 20 && !output().textContent.includes(text); i++) {
    output().scrollTop += 500
    await frames(2)
  }
  await waitFor(() => { expect(output().textContent).toContain(text) })
  await frames(3)
}

/** Types `text` at the end of the program, which then runs by itself. */
async function typeAtEnd(text: string) {
  await userEvent.click(find('.cm-content'))
  await userEvent.keyboard('{Control>}{End}{/Control}')
  await userEvent.keyboard(text)
}

test('the output stays where it is scrolled to as the file runs again', async () => {
  output().scrollTop = 1200
  await frames(5)
  const place = output().scrollTop
  expect(place).toBeGreaterThan(1000)

  const seen = new Set<number>()
  const watching = setInterval(() => { seen.add(output().scrollTop) }, 5)
  await typeAtEnd('{Enter}42')
  await waitFor(() => { expect(said()).toBe(`Ran: ${(LINES + 2).toString()} results`) })
  await frames(5)
  clearInterval(watching)
  expect([...seen]).toEqual([place])
})

test('nothing is left below the output of a program that got shorter', async () => {
  await goTo('last')
  await userEvent.click(find('.cm-content'))
  await userEvent.keyboard('{Control>}a{/Control}')
  await userEvent.keyboard('"only"')
  await waitFor(() => { expect(said()).toBe('Ran: 1 result') })
  await frames(5)
  expect(output().scrollHeight).toBe(output().clientHeight)
  expect(output().textContent).toContain('only')
})

test('another file starts at the top', async () => {
  output().scrollTop = 1200
  await frames(5)
  await userEvent.click(button('Open other.scm'))
  await waitFor(() => { expect(output().textContent).toContain('value 0') })
  expect(output().scrollTop).toBe(0)
})

test('the same outcome is said again to someone who asks for a run', async () => {
  const words = () => find('[aria-live="polite"].sr-only').firstElementChild
  const before = words()
  await userEvent.click(find('.cm-content'))
  await userEvent.keyboard('{Control>}{Enter}{/Control}')
  await waitFor(() => { expect(words()).not.toBe(before) })
  expect(words()?.textContent).toBe(before?.textContent)
})

test('an error is said with its line', async () => {
  await typeAtEnd('{Enter}(+ 1 "a")')
  await waitFor(() => {
    expect(said()).toBe(`Ran: ${(LINES + 1).toString()} results, 1 error on line ${(LINES + 2).toString()}`)
  })
})

/** The program with a definition at its end that lacks its value. */
const UNFINISHED = '{Enter}(define half'
const title = () => find('.results-title').textContent.trim()
const hasProblem = () => document.querySelector('.problem') !== null

test('the output of the last program stays while the code does not compile', async () => {
  output().scrollTop = 1200
  await frames(5)
  const seen = new Set<string>()
  const watching = setInterval(() => { seen.add(title()) }, 5)
  const topOf = (text: string) => required(
    [...output().querySelectorAll('.base-item')].find((e) => e.textContent.includes(text)), text,
  ).getBoundingClientRect().top
  const place = topOf('value 40')

  await typeAtEnd(UNFINISHED)
  await waitFor(() => { expect(hasProblem()).toBe(true) })
  await frames(3)
  expect(said()).toMatch(/^Not run: 1 error/)
  expect(output().textContent).toContain('value 40')
  expect(output().textContent).not.toContain('error')
  expect(title()).toMatch(/^Output\s*\(from previous changes\)$/)
  expect(getComputedStyle(output()).opacity).toBe('0.7')
  // Not even by what is above it now.
  expect(topOf('value 40')).toBeCloseTo(place, 0)

  // The error is part of the header, wherever the output is scrolled to.
  const problem = () => find('.problem').getBoundingClientRect()
  const { top } = problem()
  expect(top).toBeCloseTo(find('.results-toolbar').getBoundingClientRect().bottom, 0)
  for (const at of [0, output().scrollHeight, 1200 + problem().height]) {
    output().scrollTop = at
    await frames(3)
    expect(problem().top).toBe(top)
    expect(output().getBoundingClientRect().top).toBeCloseTo(problem().bottom, 0)
  }

  await userEvent.keyboard(' 1')
  await waitFor(() => { expect(said()).toMatch(/^Ran:/) })
  await frames(3)
  clearInterval(watching)
  expect(hasProblem()).toBe(false)
  expect(topOf('value 40')).toBeCloseTo(place, 0)
  expect(getComputedStyle(output()).opacity).toBe('1')
  // It said so only while that was the case, not at each pause in typing.
  expect([...seen]).toHaveLength(2)
})

test('someone who asks for a run of such code sees only its errors', async () => {
  await typeAtEnd(UNFINISHED)
  await userEvent.keyboard('{Control>}{Enter}{/Control}')
  await waitFor(() => { expect(output().textContent).toContain('rror') })
  expect(output().textContent).not.toContain('value 0')
  expect(hasProblem()).toBe(false)
  expect(title()).toBe('Output')
})

test('another file starts without the errors of the one before', async () => {
  await typeAtEnd(UNFINISHED)
  await waitFor(() => { expect(hasProblem()).toBe(true) })
  await open('other.scm')
  expect(hasProblem()).toBe(false)
  expect(title()).toBe('Output')
})

test('an output without anything in it says what it is', async () => {
  const words = '(Program output)'
  expect(output().textContent).not.toContain(words)
  await userEvent.click(find('.cm-content'))
  await userEvent.keyboard('{Control>}a{/Control}')
  await userEvent.keyboard('(define x 1')
  await waitFor(() => { expect(said()).toBe('Ran: no results') })
  // The source is there, unless one hides it.
  await waitFor(() => { expect(output().textContent).toContain('(define x 1)') })
  expect(output().textContent).not.toContain(words)
  await userEvent.click(getByRole(document.body, 'switch', { name: 'Show source with output' }))
  await waitFor(() => { expect(output().textContent).toContain(words) })
})
