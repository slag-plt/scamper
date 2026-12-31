import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole } from '@testing-library/dom'
import { EditorView } from '@codemirror/view'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { setVimBindings } from '../../src/app/web/editor-prefs'
import { shortcutsHelpOpen } from '../../src/app/web/shortcuts-help'
import { MockFileSystem } from '../stubs/mock-file-system'
import { query, required } from '../dom'
import { initialize } from '../../src/scamper'

vi.mock('../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

await initialize()

// Tab indents, so someone without a mouse could not get out of the editor, or not
// know how: nothing said that Escape and then Tab does, or that Ctrl+M has Tab move
// on. A screen reader heard only "edit text", without a name.

describe('leaving the editor with the keyboard', () => {
  let unmount: () => void

  beforeEach(async () => {
    localStorage.clear()
    setVimBindings(false)
    const fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
    await fs.saveFile('lab1.scm', '(define x\n1)')
    await fs.saveFile('notes.txt', 'a\nb')
    const wrapper = mount(IdeApp, { attachTo: document.body })
    unmount = () => { wrapper.unmount() }
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
    await open('lab1.scm')
  })

  afterEach(() => {
    unmount()
    shortcutsHelpOpen.value = false
    setVimBindings(false)
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  async function open(filename: string): Promise<void> {
    getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
    await flushPromises()
  }

  const view = (): EditorView =>
    required(EditorView.findFromDOM(query(document.body, '.codemirror-editor')), 'the file editor')

  /** @returns whether the editor keeps the last of `keys`, so that the browser does not see it */
  function keeps(...keys: [key: string, keyCode: number, isCtrl?: boolean][]): boolean {
    return keys.map(([key, keyCode, ctrlKey = false]) =>
      !fireEvent.keyDown(view().contentDOM, { key, keyCode, ctrlKey })).at(-1) ?? false
  }

  const TAB = ['Tab', 9] as [string, number]
  const ESCAPE = ['Escape', 27] as [string, number]
  const CTRL_M = ['m', 77, true] as [string, number, boolean]

  test('the editor has a name, and says how to leave it', async () => {
    getByRole(document.body, 'textbox', {
      name: 'Code of lab1.scm',
      description: 'Tab indents. To leave the editor, press Escape and then Tab.',
    })
    setVimBindings(true)
    await flushPromises()
    getByRole(document.body, 'textbox', {
      name: 'Code of lab1.scm',
      description: 'Tab indents. To leave the editor, press Escape twice and then Tab.',
    })
  })

  test('in a file that is not a program, Tab moves on anyway', async () => {
    await open('notes.txt')
    const editor = getByRole(document.body, 'textbox', { name: 'Text of notes.txt' })
    expect(editor).not.toHaveAccessibleDescription()
    expect(keeps(TAB)).toBe(false)
  })

  test('Escape and then Tab does', () => {
    expect(keeps(TAB)).toBe(true)
    expect(keeps(ESCAPE, TAB)).toBe(false)
  })

  test('also when Escape drops a selection', () => {
    view().dispatch({ selection: { anchor: 0, head: 5 } })
    expect(keeps(ESCAPE, TAB)).toBe(false)
    expect(view().state.selection.main.empty).toBe(true)
  })

  test('and Ctrl+M, until it is pressed again', () => {
    expect(keeps(CTRL_M, TAB)).toBe(false)
    expect(keeps(TAB)).toBe(false)
    expect(keeps(CTRL_M, TAB)).toBe(true)
  })

  test.each([['normal', []], ['insert', ['i']], ['visual', ['v']]])(
    'with Vim keys, in %s mode, a second Escape', async (_, keys) => {
      setVimBindings(true)
      await flushPromises()
      for (const key of keys) fireEvent.keyDown(view().contentDOM, { key })
      expect(keeps(ESCAPE, ESCAPE, TAB)).toBe(false)
      for (const key of keys) fireEvent.keyDown(view().contentDOM, { key })
      expect(keeps(CTRL_M, TAB)).toBe(false)
    })

  test('the list of shortcuts has both', async () => {
    getByRole(document.body, 'button', { name: 'Keyboard shortcuts' }).click()
    await flushPromises()
    const list = getByRole(document.body, 'dialog', { name: 'Keyboard shortcuts' })
    const rows = () => [...list.querySelectorAll('.row')].map((row) => row.textContent)
    expect(rows()).toContain('Leave the editorEscthen Tab')
    expect(rows()).toContain('Tab moves on, or indentsCtrl+M')
    setVimBindings(true)
    await flushPromises()
    expect(rows()).toContain('Leave the editorEsctwice, then Tab')
  })

  // It is taller than a small screen, so it scrolls, for which it can have the focus.
  test('the list gives the focus back when Escape closes it', async () => {
    const button = getByRole(document.body, 'button', { name: 'Keyboard shortcuts' })
    button.click()
    await flushPromises()
    const list = getByRole(document.body, 'dialog', { name: 'Keyboard shortcuts' })
    list.focus()
    expect(document.activeElement).toBe(list)
    fireEvent.keyDown(list, { key: 'Escape' })
    await flushPromises()
    expect(list.isConnected).toBe(false)
    expect(document.activeElement).toBe(button)
  })
})
