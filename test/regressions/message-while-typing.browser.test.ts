import { mount } from '@vue/test-utils'
import { findByRole, getByLabelText, getByRole, queryByRole, waitFor } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'

import IdeApp from '../../src/app/web/components/IdeApp.vue'
import ModalHost from '../../src/app/web/components/ModalHost.vue'
import SignInModal from '../../src/app/web/components/SignInModal.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import type { LiveOptions } from '../../src/app/web/live-document'
import {
  activeModal,
  dismissModal,
  modalAlert,
  modalConfirm,
} from '../../src/app/web/composables/use-modals'
import * as FS from '../../src/fs'
import { ServerUnreachableError } from '../../src/fs/unreachable'
import type { OpenFile } from '../../src/live/open-file'
import { initialize } from '../../src/scamper'
import '../../src/app/web/renderers'
import { required } from '../dom'
import { MockFileSystem } from '../stubs/mock-file-system'

// #954: a message that opened while someone was typing took the keyboard from them, and
// their next space pressed its button, so it was gone before they could read it. jsdom has
// no showModal, and gives nothing the focus by itself, so this needs a browser.

vi.mock('../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: {},
    methods: { password: true },
    user: { id: 'u1', name: 'Ada', email: 'ada@example.edu' },
  }),
  usesServerFiles: () => true,
  serverProjects: vi.fn(),
  restart: vi.fn(),
}))
/** Stands in for the server, which cannot run in a browser. */
const live = vi.hoisted(() => ({ open: vi.fn(), signOut: () => { /* no page yet */ } }))
vi.mock('../../src/app/web/live-files', () => ({
  LiveFiles: class {
    constructor(_url: string, _backend: unknown, onSignedOut: () => void) {
      live.signOut = onSignedOut
    }

    open = live.open
    close = () => undefined
  },
  MissingCodeError: class extends Error {},
}))
// Else it offers files that other tests left in this browser, maybe during the next test.
vi.mock('../../src/app/web/local-import', () => ({
  offerAgain: vi.fn(),
  offerLocalProjects: () => Promise.resolve(false),
  sayWhatWasTaken: vi.fn(),
  takeFilesAlong: vi.fn(),
}))

await initialize()

let unmount: () => void = () => undefined

afterEach(() => {
  while (activeModal.value !== null) dismissModal()
  unmount()
  Connectivity.stop()
  document.body.innerHTML = ''
})

const dialog = () => queryByRole(document.body, 'dialog')

/** Shows the IDE with `lab.scm` open, which has `contents`, and the cursor in it. */
async function openLab(contents = '') {
  localStorage.clear()
  const fs = new MockFileSystem()
  await fs.saveFile('lab.scm', contents)
  FS.setBackend({ ...FS.localBackend(fs), serverUrl: '/api/v1' })
  const text = new Y.Doc().getText()
  text.insert(0, contents)
  const given: { options: LiveOptions } = { options: {} }
  const file = {
    name: 'lab.scm', text, access: 'edit', state: 'saved', others: [], awareness: null,
    settled: () => Promise.resolve(true),
    pin: () => Promise.resolve(true),
    close: () => undefined,
  } as unknown as OpenFile & { name: string }
  live.open.mockImplementationOnce((_name, options: LiveOptions) => {
    given.options = options
    return Promise.resolve(file)
  })
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  ;(await findByRole(document.body, 'button', { name: 'Open lab.scm' })).click()
  await waitFor(() => getByRole(document.body, 'button', { name: 'Actions for lab.scm' }))

  const editor = required(document.querySelector<HTMLElement>('.cm-content'), 'the editor')
  editor.focus()
  return { text, file, given, editor }
}

test('someone who types goes on if the open file cannot be opened again (#954)', async () => {
  const { text, file, given, editor } = await openLab()
  await userEvent.keyboard('one ')
  // Somebody else gives it another name, and then the network is gone.
  live.open.mockRejectedValue(new ServerUnreachableError())
  file.name = 'lab.txt'
  given.options.onChange?.()
  await waitFor(() => { expect(Connectivity.connection.value).toBe('offline') })
  await userEvent.keyboard('two three')

  expect(text.toJSON()).toBe('one two three')
  expect(dialog()).toBeNull()
  expect(document.activeElement).toBe(editor)
})

test('someone who types when their session ends does not go on in the dialog', async () => {
  const { text } = await openLab()
  await userEvent.keyboard('one ')
  live.signOut()
  await waitFor(() => { expect(dialog()?.textContent).toContain('Your session ended') })
  await userEvent.keyboard('two three')
  expect(text.toJSON()).toBe('one ')
  expect(getByLabelText<HTMLInputElement>(document.body, 'Email').value).toBe('')
})

test('the code is as far down as it was, once that dialog is closed', async () => {
  await openLab(Array.from({ length: 500 }, (_, line) => `; ${line}`).join('\n'))
  const scroller = required(document.querySelector('.cm-scroller'), 'the editor')
  // As tall as a window, which it gets from the page of the app.
  required(document.querySelector<HTMLElement>('.ide-app'), 'the IDE').style.height = '600px'
  scroller.scrollTop = 3000
  // The editor corrects it once it knows how tall those lines are.
  let before = NaN
  await vi.waitFor(async () => {
    before = scroller.scrollTop
    await new Promise((resolve) => setTimeout(resolve, 100))
    expect([before > 1000, scroller.scrollTop]).toEqual([true, before])
  })

  live.signOut()
  await waitFor(() => { expect(scroller.isConnected).toBe(false) })
  await userEvent.keyboard('{Escape}')
  await waitFor(() => { expect(scroller.isConnected).toBe(true) })
  await waitFor(() => { expect(scroller.scrollTop).toBeCloseTo(before, -1) })
})

describe('a message', () => {
  let field: HTMLElement

  beforeEach(() => {
    document.body.innerHTML = '<button>Act</button><div></div>'
    const host = mount(ModalHost, { attachTo: document.body.querySelector('div') ?? '' })
    unmount = () => { host.unmount() }
  })

  test.each([
    ['a text field', '<textarea></textarea>'],
    ['an editor', '<div contenteditable="true"></div>'],
  ])('is not answered by what is typed into %s', async (_, html) => {
    document.body.insertAdjacentHTML('afterbegin', html)
    field = document.body.firstElementChild as HTMLElement
    field.focus()
    const answers: (boolean | undefined)[] = []
    void modalAlert({ title: 'First', message: 'Read this' }).then(() => answers.push(undefined))
    void modalConfirm({ title: 'Second', message: 'Go there?' }).then((is) => answers.push(is))
    for (const title of ['First', 'Second']) {
      await waitFor(() => { expect(dialog()?.textContent).toContain(title) })
      await userEvent.keyboard('and so on{Enter} ')
      expect(dialog()?.textContent).toContain(title)
      // Tab gets to its buttons, and Esc closes it as always.
      if (title === 'First') await userEvent.keyboard('{Tab}{Enter}')
      else await userEvent.keyboard('{Escape}')
    }
    await waitFor(() => { expect(answers).toEqual([undefined, false]) })
    expect(document.activeElement).toBe(field)
  })

  test('is answered with Enter by whoever pressed a button for it', async () => {
    const button = getByRole(document.body, 'button', { name: 'Act' })
    button.focus()
    const answer = modalConfirm({ message: 'Delete it?' })
    await waitFor(() => { expect(dialog()).not.toBeNull() })
    await userEvent.keyboard('{Enter}')
    expect(await answer).toBe(true)
    await waitFor(() => { expect(document.activeElement).toBe(button) })
  })
})

test('signing in begins with the address, for whoever pressed a button for it', async () => {
  document.body.innerHTML = '<button>Sign in</button>'
  const props = { open: false, methods: { password: true }, busy: false, error: null }
  const signIn = mount(SignInModal, { attachTo: document.body, props })
  unmount = () => { signIn.unmount() }
  getByRole(document.body, 'button', { name: 'Sign in' }).focus()
  await signIn.setProps({ open: true })
  await userEvent.keyboard('ada@example.edu')
  expect(getByLabelText<HTMLInputElement>(document.body, 'Email').value).toBe('ada@example.edu')
})
