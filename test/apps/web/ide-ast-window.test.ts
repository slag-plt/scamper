import { flushPromises, mount } from '@vue/test-utils'
import {
  findByRole,
  fireEvent,
  getAllByRole,
  getByRole,
  queryByRole,
  within,
} from '@testing-library/dom'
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

  /** The outline, which is a labelled group of buttons rather than a tree. */
  function outline(): HTMLElement | null {
    return queryByRole(panel(), 'group', { name: 'Abstract syntax tree' })
  }

  /** What the window's live regions are saying, leaving out the silent ones. */
  function statuses(): string[] {
    return getAllByRole(panel(), 'status')
      .map((s) => s.textContent.trim())
      .filter((text) => text !== '')
  }

  /** Opens `filename` from the file drawer. */
  async function open(filename: string) {
    getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
    await flushPromises()
  }

  /** Presses `key` on whatever has focus, and says whether it was claimed. */
  function press(key: string, init: KeyboardEventInit = {}): boolean {
    const event = new KeyboardEvent('keydown', {
      key,
      bubbles: true,
      cancelable: true,
      ...init,
    })
    ;(document.activeElement ?? document.body).dispatchEvent(event)
    return event.defaultPrevented
  }

  const focused = () => document.activeElement?.textContent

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
      const tree = outline()
      expect(
        [...(tree?.querySelectorAll('button') ?? [])].map((b) => b.textContent),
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

  test('an arrow with nowhere to go stays put, but is still claimed', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      node('Define, Level 1, item 1 of 2').focus()
      // A statement has no parent, and the first has no left sibling.
      expect(press('ArrowUp')).toBe(true)
      expect(focused()).toBe('Define')
      expect(press('ArrowLeft')).toBe(true)
      expect(focused()).toBe('Define')
      node('Name square, Level 2, item 1 of 2').focus()
      expect(press('ArrowLeft')).toBe(true)
      expect(focused()).toBe('Name square')
    } finally {
      wrapper.unmount()
    }
  })

  test('an arrow with a modifier is left to the browser', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      node('Lambda, Level 2, item 2 of 2').focus()
      // Alt+Left is Back; taking it would trap someone in the panel.
      expect(press('ArrowLeft', { altKey: true })).toBe(false)
      expect(press('ArrowDown', { ctrlKey: true })).toBe(false)
      expect(focused()).toBe('Lambda')
    } finally {
      wrapper.unmount()
    }
  })

  test('an edit leaves it out of sync until it is refreshed', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      expect(statuses()).toEqual([])

      await edit('(+ 1 2)')
      // Said in a live region, so a screen reader hears it.
      expect(statuses()).toEqual(['(Out of sync with the code)'])
      // A snapshot: the tree still shows the code it was taken of.
      expect(queryByRole(panel(), 'button', { name: /^Define/ })).not.toBeNull()

      getByRole(panel(), 'button', { name: 'Refresh syntax tree' }).click()
      await flushPromises()
      expect(statuses()).toEqual([])
      expect(queryByRole(panel(), 'button', { name: /^Define/ })).toBeNull()
      expect(node('Application, Level 1, item 1 of 1')).toBeTruthy()
    } finally {
      wrapper.unmount()
    }
  })

  test('a program that does not parse shows what can be read, and says why', async () => {
    const wrapper = await mountIde('(+ 1 2)\n(define f (if a . b))')
    try {
      await showTree()
      expect(queryByRole(panel(), 'button', { name: /^Define/ })).not.toBeNull()
      expect(getByRole(panel(), 'button', { name: /^Error \./ })).toBeTruthy()
      const said = statuses().join(' ')
      expect(said).toContain('This tree is a best guess, because of a syntax error')
      expect(said).toMatch(/\(line 2, column \d+\)/)
    } finally {
      wrapper.unmount()
    }
  })

  test('a parse error found by Refresh is said in a region already there', async () => {
    // A live region inserted along with its text is often not announced, so
    // the error has to arrive in one that was on the page before it.
    const wrapper = await mountIde()
    try {
      await showTree()
      const before = getAllByRole(panel(), 'status')
      await edit('(define)')
      getByRole(panel(), 'button', { name: 'Refresh syntax tree' }).click()
      await flushPromises()

      const after = getAllByRole(panel(), 'status')
      expect(after).toHaveLength(before.length)
      after.forEach((region, i) => {
        expect(region).toBe(before[i])
      })
      expect(statuses().join(' ')).toContain(
        'This tree is a best guess, because of a syntax error',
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
      expect(outline()).toBeNull()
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

  test('opening another program moves the tree to it', async () => {
    await fs.saveFile('b.scm', '(+ 1 2)')
    const wrapper = await mountIde()
    try {
      await showTree()
      await open('b.scm')
      expect(node('Application, Level 1, item 1 of 1')).toBeTruthy()
      expect(queryByRole(panel(), 'button', { name: /^Define/ })).toBeNull()
    } finally {
      wrapper.unmount()
    }
  })

  test('the tree moves as soon as the new file is in, not after the listing', async () => {
    // Until it moves, a click would select a range of the old file in the new.
    await fs.saveFile('b.scm', '(+ 1 2)')
    const wrapper = await mountIde()
    try {
      await showTree()
      let release = () => {
        /* replaced below */
      }
      const list = fs.getFileList.bind(fs)
      vi.spyOn(fs, 'getFileList').mockImplementation(async () => {
        await new Promise<void>((resolve) => {
          release = resolve
        })
        return list()
      })
      await open('b.scm')
      // The file list is still loading here.
      expect(node('Application, Level 1, item 1 of 1')).toBeTruthy()
      release()
      await flushPromises()
    } finally {
      wrapper.unmount()
    }
  })

  test('opening a file that is not a program closes it', async () => {
    await fs.saveFile('notes.txt', 'just some notes')
    const wrapper = await mountIde()
    try {
      await showTree()
      await open('notes.txt')
      expect(astWindow()).toBeNull()
    } finally {
      wrapper.unmount()
    }
  })

  test('renaming the open file keeps it', async () => {
    // Regression: a rename passes through no open file at all, which closed it.
    const wrapper = await mountIde()
    try {
      await showTree()
      getByRole(document.body, 'button', { name: 'Actions for a.scm' }).click()
      await flushPromises()
      getByRole(document.body, 'menuitem', { name: /^Rename/ }).click()
      await flushPromises()
      const prompt = await findByRole(document.body, 'dialog', {
        name: 'Rename file',
      })
      fireEvent.input(getByRole(prompt, 'textbox'), {
        target: { value: 'renamed.scm' },
      })
      getByRole(prompt, 'button', { name: 'OK' }).click()
      await flushPromises()

      expect(await fs.fileExists('renamed.scm')).toBe(true)
      expect(node('Define, Level 1, item 1 of 2')).toBeTruthy()
    } finally {
      wrapper.unmount()
    }
  })

  test('uploading a new version of the open file moves the tree to it', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      fireEvent.drop(getByRole(document.body, 'button', { name: 'Open a.scm' }), {
        dataTransfer: { types: ['Files'], files: [new File(['(display "new")'], 'a.scm')] },
      })
      await flushPromises()
      const confirm = getByRole(document.body, 'dialog', { name: 'Overwrite file' })
      getByRole(confirm, 'button', { name: 'Overwrite' }).click()
      await vi.waitFor(() => {
        expect(astWindow()?.textContent).toContain('"new"')
      })
    } finally {
      wrapper.unmount()
    }
  })

  test('closing the file closes it', async () => {
    const wrapper = await mountIde()
    try {
      await showTree()
      getByRole(document.body, 'menuitem', { name: 'File' }).click()
      await flushPromises()
      within(getByRole(document.body, 'menu'))
        .getByRole('menuitem', { name: /^Close File/ })
        .click()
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
