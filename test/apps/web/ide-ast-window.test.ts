import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, getByRole, queryByRole, within } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { mockEditorHandle } from '../../stubs/mock-editor-handle'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'

vi.mock('../../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)

await initialize()

const SQUARE = '(define square (lambda (x) (* x x)))\n(square 3)'

// The syntax tree panel: the open file's AST as an outline a screen reader can
// walk, with a written description under it, and as a diagram.
describe('IDE syntax tree window', () => {
  let fs: MockFileSystem

  beforeEach(() => {
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
  })

  afterEach(() => {
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  /** Mounts the IDE over `src` and opens it. */
  async function mountIde(src = SQUARE, filename = 'a.scm') {
    await fs.saveFile(filename, src)
    const wrapper = mount(IdeApp, { attachTo: document.body })
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
    getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
    await flushPromises()
    return wrapper
  }

  async function showTree() {
    getByRole(document.body, 'button', { name: 'Show syntax tree' }).click()
    await flushPromises()
  }

  function astWindow(): HTMLElement | null {
    return document.querySelector<HTMLElement>('[data-panel="ast"]')
  }

  /** The window, which the test expects to be open. */
  function panel(): HTMLElement {
    const found = astWindow()
    if (found === null) throw new Error('the syntax tree window is not open')
    return found
  }

  /** A node's button, by the label a screen reader announces for it. */
  function node(label: string): HTMLElement {
    return getByRole(panel(), 'button', { name: label })
  }

  /** Types `src` into the editor, as an edit. */
  async function edit(src: string) {
    const textarea = getByRole<HTMLTextAreaElement>(document.body, 'textbox', {
      name: 'Source code',
    })
    textarea.value = src
    textarea.dispatchEvent(new Event('input'))
    await flushPromises()
  }

  test('the button opens a window on the file as a tree', async () => {
    const wrapper = await mountIde()
    try {
      expect(astWindow()).toBeNull()
      await showTree()
      expect(astWindow()).not.toBeNull()
      const tree = getByRole(panel(), 'tree')
      expect(
        [...tree.querySelectorAll('button')].map((b) => b.textContent),
      ).toEqual([
        'Define',
        'Name square',
        'Lambda',
        'Parameter x',
        'Application',
        'Identifier *',
        'Identifier x',
        'Identifier x',
        'Application',
        'Identifier square',
        'Number 3',
      ])
    } finally {
      wrapper.unmount()
    }
  })

  test('each node is announced with its level and position', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      expect(node('Define, Level 1, item 1 of 2')).toBeTruthy()
      expect(node('Lambda, Level 2, item 2 of 2')).toBeTruthy()
      expect(node('Number 3, Level 2, item 2 of 2')).toBeTruthy()
    } finally {
      wrapper.unmount()
    }
  })

  test('the description reads the file out', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      const description = getByRole(panel(), 'region', {
        name: 'Description of the syntax tree',
      })
      expect(description.textContent).toContain(
        'The source file contains the definition of square.',
      )
      expect(description.textContent).toContain(
        'The application of square contains: square, 3.',
      )
    } finally {
      wrapper.unmount()
    }
  })

  test('choosing a node selects its code', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      node('Lambda, Level 2, item 2 of 2').click()
      await flushPromises()
      const selection = mockEditorHandle.selection
      expect(selection).not.toBeNull()
      expect(SQUARE.slice(selection?.from, selection?.to)).toBe('(lambda (x) (* x x))')
    } finally {
      wrapper.unmount()
    }
  })

  test('the arrow keys move between parent, children, and siblings', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      const press = (key: string) => {
        ;(document.activeElement ?? document.body).dispatchEvent(
          new KeyboardEvent('keydown', { key, bubbles: true }),
        )
      }
      const focused = () => document.activeElement?.textContent

      node('Define, Level 1, item 1 of 2').focus()
      press('ArrowDown')
      expect(focused()).toBe('Name square')
      press('ArrowRight')
      expect(focused()).toBe('Lambda')
      press('ArrowRight')
      // The last child: there is nowhere further to go.
      expect(focused()).toBe('Lambda')
      press('ArrowDown')
      expect(focused()).toBe('Parameter x')
      press('ArrowUp')
      expect(focused()).toBe('Lambda')
      press('ArrowLeft')
      expect(focused()).toBe('Name square')
      press('ArrowUp')
      expect(focused()).toBe('Define')
      // The statements are siblings of one another.
      press('ArrowRight')
      expect(focused()).toBe('Application')
    } finally {
      wrapper.unmount()
    }
  })

  test('an edit leaves it out of sync until it is refreshed', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      expect(panel().textContent).not.toContain('Out of sync')

      await edit('(+ 1 2)')
      expect(panel().textContent).toContain('Out of sync')
      // A snapshot: the tree still shows the code it was taken of.
      expect(queryByRole(panel(), 'button', { name: /^Define/ })).not.toBeNull()

      getByRole(panel(), 'button', { name: 'Refresh syntax tree' }).click()
      await flushPromises()
      expect(panel().textContent).not.toContain('Out of sync')
      expect(queryByRole(panel(), 'button', { name: /^Define/ })).toBeNull()
      expect(node('Application, Level 1, item 1 of 1')).toBeTruthy()
    } finally {
      wrapper.unmount()
    }
  })

  test('a program that does not parse says why instead', async () => {
    const wrapper = await mountIde('(define)')
    try {
      await showTree()
      expect(queryByRole(panel(), 'tree')).toBeNull()
      expect(getByRole(panel(), 'status').textContent).toContain(
        'The syntax tree needs a program that parses',
      )
    } finally {
      wrapper.unmount()
    }
  })

  test('the diagram draws the same tree', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      getByRole(panel(), 'button', { name: /Diagram/ }).click()
      await flushPromises()
      expect(queryByRole(panel(), 'tree')).toBeNull()
      const boxes = [...panel().querySelectorAll('.box')].map((b) => b.textContent)
      expect(boxes).toContain('Lambda')
      expect(boxes).toHaveLength(11)
    } finally {
      wrapper.unmount()
    }
  })

  test('closing the window takes it away', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      getByRole(document.body, 'button', { name: 'Close Syntax Tree' }).click()
      await flushPromises()
      expect(astWindow()).toBeNull()
    } finally {
      wrapper.unmount()
    }
  })

  test('the View menu opens it too', async () => {
    const wrapper = await mountIde()
    try {
      getByRole(document.body, 'menuitem', { name: 'View' }).click()
      await flushPromises()
      within(getByRole(document.body, 'menu'))
        .getByRole('menuitem', { name: 'Syntax Tree' })
        .click()
      await flushPromises()
      expect(astWindow()).not.toBeNull()
    } finally {
      wrapper.unmount()
    }
  })

  test('a file that is not a program has no tree to show', async () => {
    const wrapper = await mountIde('just some notes', 'notes.txt')
    try {
      expect(
        getByRole<HTMLButtonElement>(document.body, 'button', {
          name: 'Show syntax tree',
        }).disabled,
      ).toBe(true)
    } finally {
      wrapper.unmount()
    }
  })
})
