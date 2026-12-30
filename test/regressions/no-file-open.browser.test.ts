import { mount } from '@vue/test-utils'
import { getByRole, waitFor } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import '../../src/app/web/renderers'
import { MockFileSystem } from '../stubs/mock-file-system'

// Without a file, the editor looked as if one could type in it, and could not. Now
// something else is in its place, and the cursor must not get behind that.

await initialize()

let unmount: () => void = () => undefined

beforeEach(async () => {
  localStorage.clear()
  FS.setBackend(FS.localBackend(new MockFileSystem()))
  const wrapper = mount(IdeApp, { attachTo: document.body })
  unmount = () => { wrapper.unmount() }
  await waitFor(() => button('New Program…'))
})

afterEach(() => {
  unmount()
  document.body.innerHTML = ''
})

const button = (name: string) => getByRole(document.body, 'button', { name })
const editor = () => document.querySelector<HTMLElement>('.cm-content')

test('the keyboard goes to what is there, and not to the editor behind it', async () => {
  button('New Program…').focus()
  await userEvent.keyboard('{Tab}')
  expect(document.activeElement).toBe(button('Open an Example'))
  await userEvent.keyboard('{Shift>}{Tab}{Tab}{/Shift}')
  expect(editor()?.contains(document.activeElement)).toBe(false)
  expect(document.querySelector('.ide-statusbar')?.textContent).toBe('')
})

test('one can type in the example at once, although its button is gone', async () => {
  await userEvent.click(button('Open an Example'))
  await waitFor(() => { expect(document.activeElement).toBe(editor()) })
  await userEvent.keyboard('(house 9 "red")')
  expect(editor()?.textContent).toContain('(house 9 "red")')
})
