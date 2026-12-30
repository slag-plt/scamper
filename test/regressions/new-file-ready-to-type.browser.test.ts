import { mount } from '@vue/test-utils'
import { getByRole, queryByRole, waitFor } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import '../../src/app/web/renderers'
import { MockFileSystem } from '../stubs/mock-file-system'

// After making a file, the button that did it had the focus again, so the first space
// asked for another file, and someone who clicked in the editor went on within the comment
// at its top. jsdom has no showModal, and the stub of the editor no cursor.

await initialize()

let fs: MockFileSystem
let unmount: () => void = () => undefined

beforeEach(() => {
  localStorage.clear()
  fs = new MockFileSystem()
  FS.setBackend(FS.localBackend(fs))
})

afterEach(() => {
  unmount()
  vi.restoreAllMocks()
  document.body.innerHTML = ''
})

const button = (name: string) => getByRole(document.body, 'button', { name })
const editor = () => {
  const el = document.querySelector<HTMLElement>('.cm-content')
  if (el === null) throw new Error('There is no editor')
  return el
}
const lines = () => [...editor().querySelectorAll('.cm-line')].map((line) => line.textContent)

/** Makes the file `name` with the keyboard. */
async function make(name: string) {
  const wrapper = mount(IdeApp, { attachTo: document.body })
  unmount = () => { wrapper.unmount() }
  await waitFor(() => button('Create file'))
  button('Create file').focus()
  await userEvent.keyboard('{Enter}')
  const dialog = await waitFor(() => getByRole(document.body, 'dialog', { name: 'New file' }))
  await userEvent.fill(getByRole(dialog, 'textbox'), name)
  await userEvent.keyboard('{Enter}')
}

test('what is typed next is the program', async () => {
  await make('lab.scm')
  await waitFor(() => { expect(document.activeElement).toBe(editor()) })
  await userEvent.keyboard('(+ 1 2)')
  expect(lines()).toEqual(['; lab.scm', '', '(+ 1 2)'])
  expect(queryByRole(document.body, 'dialog')).toBeNull()
})

test('a click below the comment does not go into it', async () => {
  await make('lab.scm')
  await waitFor(() => { expect(lines()[0]).toBe('; lab.scm') })
  const { width, height } = editor().getBoundingClientRect()
  await userEvent.click(editor(), { position: { x: width / 2, y: height - 5 } })
  await userEvent.keyboard('(+ 1 2)')
  expect(lines()).toEqual(['; lab.scm', '', '(+ 1 2)'])
})

test('someone who has gone elsewhere meanwhile stays there', async () => {
  const load = fs.loadFile.bind(fs)
  vi.spyOn(fs, 'loadFile').mockImplementation((name) => {
    if (name === 'lab.scm') getByRole(document.body, 'searchbox').focus()
    return load(name)
  })
  await make('lab.scm')
  await waitFor(() => { expect(lines()[0]).toBe('; lab.scm') })
  await new Promise((resolve) => setTimeout(resolve, 50))
  expect(document.activeElement).toBe(getByRole(document.body, 'searchbox'))
})
