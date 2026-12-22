import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole } from '@testing-library/dom'
import { EditorView } from '@codemirror/view'
import { getCM, Vim } from '@replit/codemirror-vim'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { setVimBindings } from '../../../src/app/web/editor-prefs'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { query, required } from '../../dom'
import { initialize } from '../../../src/scamper'

vi.mock('../../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

await initialize()

// Vim key bindings (#780), off unless asked for. Run against the real editor in
// the real IDE: what is worth checking is the order Vim's keys, the editor's
// and the app's are offered a key in, and a stand-in for any of them has none.

const SOURCE = '(+ 1 2)\n(+ 3 4)\n'

describe('Vim key bindings', () => {
  let fs: MockFileSystem
  let unmount: () => void

  beforeEach(async () => {
    localStorage.clear()
    setVimBindings(false)
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
    await fs.saveFile('a.scm', SOURCE)
    await fs.saveFile('b.scm', '"other"')

    const wrapper = mount(IdeApp, { attachTo: document.body })
    unmount = () => { wrapper.unmount() }
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
    await open('a.scm')
  })

  afterEach(() => {
    unmount()
    setVimBindings(false)
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  async function open(filename: string): Promise<void> {
    getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
    await flushPromises()
  }

  /** The file editor's view. */
  const view = (): EditorView =>
    required(
      EditorView.findFromDOM(query(document.body, '.codemirror-editor')),
      'the file editor',
    )

  const doc = () => view().state.doc.toString()

  /** Vim's own line under the editor, or null when it is not there. */
  const status = () =>
    document.querySelector('.codemirror-editor .cm-vim-panel')?.textContent ??
    null

  /** Presses each of `keys`, as a person would. */
  function press(...keys: string[]): void {
    for (const key of keys) fireEvent.keyDown(view().contentDOM, { key })
  }

  function pressCtrl(key: string): void {
    fireEvent.keyDown(view().contentDOM, { key, ctrlKey: true })
  }

  async function turnOn(): Promise<void> {
    setVimBindings(true)
    await flushPromises()
  }

  /** The preference as a page loaded now would find it. */
  async function rememberedSetting(): Promise<boolean> {
    vi.resetModules()
    const fresh = await import('../../../src/app/web/editor-prefs')
    return fresh.vimBindings.value
  }

  test('are off to begin with', async () => {
    localStorage.clear()
    expect(await rememberedSetting()).toBe(false)
    expect(status()).toBeNull()
    press('d', 'd')
    expect(doc()).toBe(SOURCE)
  })

  test('are turned on from the preferences pane, and remembered', async () => {
    pressCtrl(',')
    await flushPromises()
    fireEvent.click(
      getByRole(document.body, 'checkbox', { name: 'Vim keys', hidden: true }),
    )
    await flushPromises()
    expect(status()).toContain('NORMAL')

    expect(await rememberedSetting()).toBe(true)
  })

  test('apply to the open file at once, and come off again', async () => {
    await turnOn()
    press('d', 'd')
    expect(doc()).toBe('(+ 3 4)\n')
    press('u')
    expect(doc()).toBe(SOURCE)

    setVimBindings(false)
    await flushPromises()
    expect(status()).toBeNull()
    press('d', 'd')
    expect(doc()).toBe(SOURCE)
  })

  test('apply to a file opened afterwards', async () => {
    await turnOn()
    await open('b.scm')
    expect(status()).toContain('NORMAL')
    press('x')
    expect(doc()).toBe('other"')
  })

  test('show which mode the editor is in', async () => {
    await turnOn()
    press('i')
    expect(status()).toContain('INSERT')
    press('Escape')
    expect(status()).toContain('NORMAL')
    press('V')
    expect(status()).toContain('VISUAL LINE')
  })

  test("an insert leaves the editor's own keys working", async () => {
    await turnOn()
    press('i')
    // `'` and Ctrl-; are Scamper's bindings (codemirror.ts, comment.ts).
    press("'")
    expect(doc()).toBe(`'${SOURCE}`)
    pressCtrl(';')
    expect(doc()).toBe(`; '${SOURCE}`)
  })

  test('take a chord Vim uses, and leave the ones it does not', async () => {
    await turnOn()
    pressCtrl(';')
    expect(doc()).toBe(`; ${SOURCE}`)
    // Pages down, where it would otherwise open Find.
    const before = view().state.selection.main.head
    pressCtrl('f')
    expect(document.querySelector('.cm-search')).toBeNull()
    expect(view().state.selection.main.head).toBeGreaterThan(before)
  })

  test("leave the app's own chords alone", async () => {
    await turnOn()
    press('d', 'd')
    pressCtrl('s')
    await flushPromises()
    expect(await fs.loadFile('a.scm')).toBe('(+ 3 4)\n')
  })

  // Vim used to stay in visual mode over the text that was cut, so the next
  // command took more of the line with it.
  test('a cut from the menu ends the selection for Vim too', async () => {
    // jsdom has no clipboard to cut to.
    Object.defineProperty(navigator, 'clipboard', {
      value: { writeText: () => Promise.resolve() },
      configurable: true,
    })
    try {
      await turnOn()
      press('l', 'v', 'l')
      expect(status()).toContain('VISUAL')
      fireEvent.click(getByRole(document.body, 'menuitem', { name: 'Edit' }))
      await flushPromises()
      fireEvent.click(getByRole(document.body, 'menuitem', { name: /^Cut/ }))
      await flushPromises()
      expect(doc()).toBe('(1 2)\n(+ 3 4)\n')
      expect(status()).toContain('NORMAL')
      press('x')
      expect(doc()).toBe('( 2)\n(+ 3 4)\n')
    } finally {
      Reflect.deleteProperty(navigator, 'clipboard')
    }
  })

  test(':w saves the file', async () => {
    await turnOn()
    press('d', 'd')
    expect(await fs.loadFile('a.scm')).toBe(SOURCE)
    Vim.handleEx(required(getCM(view()), 'Vim to be on') as never, 'w')
    await flushPromises()
    expect(await fs.loadFile('a.scm')).toBe('(+ 3 4)\n')
  })
})
