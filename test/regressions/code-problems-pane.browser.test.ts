import { getByRole, queryByRole, waitFor, within } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { createApp } from 'vue'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import { setPaneWanted } from '../../src/app/web/code-problems'
import '../../src/app/web/index.css'
import '../../src/app/web/renderers'
import { required } from '../dom'
import { MockFileSystem } from '../stubs/mock-file-system'

// Half-typed code replaced the output of the last program with an error, at nearly every
// pause. Now what the compiler says is in a pane under the code, and the output stays.

await initialize()

const LINES = 60
const LONG = Array.from({ length: LINES }, (_, i) => `"value ${i.toString()}"`).join('\n')

let app: ReturnType<typeof createApp>
let fs: MockFileSystem

beforeEach(async () => {
  localStorage.clear()
  setPaneWanted(true)
  fs = new MockFileSystem()
  await fs.saveFile('long.scm', LONG)
  await fs.saveFile('broken.scm', '"fine"\n(define x\n')
  await fs.saveFile('words.scm', '(define-export word "hello")')
  await fs.saveFile('main.scm', '(import "words.scm")\nword')
  await fs.saveFile('notes.txt', '(not code')
  FS.setBackend(FS.localBackend(fs))
  document.body.innerHTML = '<div id="app"></div>'
  app = createApp(IdeApp)
  app.mount('#app')
  await waitFor(() => button('Open long.scm'))
})

afterEach(() => {
  app.unmount()
  document.body.innerHTML = ''
})

const button = (name: string | RegExp) => getByRole(document.body, 'button', { name })
const find = (selector: string) =>
  required(document.querySelector<HTMLElement>(selector), selector)
const output = () => find('.output-scroll')
const title = () => find('.results-title').textContent.trim()
const said = () => find('[aria-live="polite"].sr-only').textContent.trim()
const cursorBottom = () => find('.cm-cursor-primary').getBoundingClientRect().bottom

const pane = () => getByRole(document.body, 'region', { name: 'Code Problems' })
const bar = () => within(pane()).getByRole('button', { name: /^Code Problems/ })
/** What the bar counts. */
const count = () => bar().textContent.replace('Code Problems', '').trim()
const isOpen = () => bar().getAttribute('aria-expanded') === 'true'
const rows = () => within(pane()).queryAllByRole('listitem').map((row) => ({
  is: within(row).getByRole('img').getAttribute('aria-label'),
  says: row.textContent.trim(),
}))

async function open(name: string, shows: string) {
  await userEvent.click(button(`Open ${name}`))
  await waitFor(() => { expect(output().textContent).toContain(shows) })
}

const frames = async (count: number) => {
  for (let i = 0; i < count; i++) await new Promise(requestAnimationFrame)
}

/** Types `text` at the end of the program, which then runs by itself. */
async function typeAtEnd(text: string) {
  await userEvent.click(find('.cm-content'))
  await userEvent.keyboard('{Control>}{End}{/Control}')
  await userEvent.keyboard(text)
}

const pressRun = () => userEvent.keyboard('{Control>}{Enter}{/Control}')

const PAUSE = { timeout: 5000 }

test('code that someone is typing leaves the output alone, and the pane waits', async () => {
  await open('long.scm', 'value 0')
  expect(count()).toBe('none')
  output().scrollTop = 1000
  await frames(5)
  const before = { place: output().scrollTop, text: output().textContent }
  const titles = new Set<string>()
  const watching = new MutationObserver(() => { titles.add(title()) })
  watching.observe(find('.results-toolbar'), { subtree: true, childList: true, characterData: true })

  await typeAtEnd('{Enter}(define half')
  await waitFor(() => { expect(count()).toBe('1 error') })
  expect(isOpen()).toBe(false)
  await waitFor(() => { expect(isOpen()).toBe(true) }, PAUSE)
  expect(rows()).toEqual([
    { is: 'Error', says: expect.stringMatching(/line 61$/) as string }])
  expect(said()).toBe('Code Problems: 1 error on line 61')
  await frames(3)
  // The end of the code, where they are typing, is not behind it.
  expect(cursorBottom()).toBeLessThanOrEqual(pane().getBoundingClientRect().top)

  await userEvent.keyboard(' 1)')
  await waitFor(() => { expect(isOpen()).toBe(false) })
  expect(count()).toBe('none')
  expect({ place: output().scrollTop, text: output().textContent }).toEqual(before)
  await waitFor(() => { expect(said()).toMatch(/^Ran: 60 results/) }, PAUSE)
  watching.disconnect()
  // It has not said anything about the output meanwhile.
  expect(title()).toBe('Output')
  expect([...titles].filter((t) => t !== 'Output')).toEqual([])
}, 20_000)

test('pressing Run on such code opens the pane, and says what the output is of', async () => {
  await open('main.scm', 'hello')
  await typeAtEnd('{Enter}(define half')
  await waitFor(() => { expect(isOpen()).toBe(true) }, PAUSE)
  await userEvent.click(bar())
  expect(isOpen()).toBe(false)
  expect(title()).toBe('Output')

  await userEvent.click(find('.cm-content'))
  await pressRun()
  await waitFor(() => { expect(isOpen()).toBe(true) })
  expect(title()).toMatch(/^Output\s*Last working run$/)
  expect(output().textContent).toContain('hello')
  expect(output().textContent).not.toContain('rror')

  // The editor has closed the bracket for them.
  await typeAtEnd('{ArrowLeft} 1')
  await waitFor(() => { expect(title()).toBe('Output') }, PAUSE)
}, 20_000)

test('a run right after a key tells of the code as it is, not as it was', async () => {
  await open('main.scm', 'hello')
  await typeAtEnd('{Enter}(define half')
  await pressRun()
  await waitFor(() => { expect(said()).toBe('Code Problems: 1 error on line 3') }, { timeout: 400 })
  expect(isOpen()).toBe(true)
})

test('a warning is there too, and what goes wrong while running is in the output', async () => {
  await open('main.scm', 'hello')
  await typeAtEnd('{Enter}(hous 3){Enter}(car null){Enter}')
  await waitFor(() => { expect(isOpen()).toBe(true) }, PAUSE)
  expect(rows()).toEqual([{ is: 'Warning', says: "Undefined variable 'hous'line 3" }])
  expect(count()).toBe('1 warning')
  await waitFor(() => { expect(output().textContent).toContain('car') }, PAUSE)
  expect(output().textContent).toContain('hous')
})

test('a click on a problem selects its code, and pointing at it marks it', async () => {
  await open('broken.scm', 'Nothing ran, because the code has problems.')
  await waitFor(() => { expect(isOpen()).toBe(true) }, PAUSE)
  const row = within(pane()).getByRole('button', { name: /never closed/ })
  await userEvent.hover(row)
  await waitFor(() => { expect(document.querySelector('.cm-error-mark')).not.toBeNull() })
  await userEvent.click(row)
  await waitFor(() => { expect(document.activeElement).toBe(find('.cm-content')) })
  expect(find('.ide-statusbar').textContent).toContain('Ln 2')
})

test('an error in an imported file is at the import, and the output stays', async () => {
  await open('main.scm', 'hello')
  await userEvent.click(find('.cm-content'))
  await fs.saveFile('words.scm', '(define-export word "bye"')
  await pressRun()
  await waitFor(() => { expect(isOpen()).toBe(true) })
  expect(rows()).toEqual([
    { is: 'Error', says: 'The file \'words.scm\' has an error on line 1: This "(" is never closed.line 1' }])
  await waitFor(() => { expect(title()).toMatch(/Last working run$/) })
  expect(output().textContent).toContain('hello')

  // Nothing in this file changes as that one is mended.
  await fs.saveFile('words.scm', '(define-export word "bye")')
  await pressRun()
  await waitFor(() => { expect(output().textContent).toContain('bye') })
  await waitFor(() => { expect(count()).toBe('none') })
  expect(isOpen()).toBe(false)
  expect(title()).toBe('Output')
})

test('each file has its own, and what is not a program has none', async () => {
  await open('broken.scm', 'Nothing ran, because the code has problems.')
  await waitFor(() => { expect(isOpen()).toBe(true) }, PAUSE)
  await open('main.scm', 'hello')
  await waitFor(() => { expect(count()).toBe('none') })
  expect(isOpen()).toBe(false)
  await userEvent.click(button('Open notes.txt'))
  await waitFor(() => {
    expect(queryByRole(document.body, 'region', { name: 'Code Problems' })).toBeNull()
  })
})

test('many problems leave most of the room to the code', async () => {
  await fs.saveFile('main.scm', Array.from({ length: 50 }, (_, i) => `(f${i.toString()})`).join('\n'))
  await userEvent.click(button('Open main.scm'))
  await waitFor(() => { expect(isOpen()).toBe(true) }, PAUSE)
  expect(count()).toBe('50 warnings')
  const list = within(pane()).getByRole('list')
  expect(list.scrollHeight).toBeGreaterThan(list.clientHeight)
  const code = find('.cm-editor').getBoundingClientRect().height
  expect(code).toBeGreaterThan(pane().getBoundingClientRect().height)
})
