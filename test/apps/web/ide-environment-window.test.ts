import { flushPromises, mount } from '@vue/test-utils'
import {
  findByRole,
  getByRole,
  queryAllByRole,
  within,
} from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { mockEditorHandle } from '../../stubs/mock-editor-handle'
import Scamper, { initialize } from '../../../src/scamper'
import { setValueCategory } from '../../../src/app/web/output-prefs'
import { setLiveEvaluation } from '../../../src/app/web/run-prefs'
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

const PROGRAM = `(define x 5)
(define lst (list 1 2))
(struct point (x y))
(define p (point 1 2))`

// The environment panel: what the last run of the file defined, each binding
// drawn as its name pointing to its value (see src/lpm/renderers/draw.ts).
describe('IDE environment window', () => {
  let fs: MockFileSystem

  beforeEach(() => {
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
    // Runs happen when a test says so, not when a file opens.
    setLiveEvaluation(false)
  })

  afterEach(() => {
    vi.restoreAllMocks()
    setLiveEvaluation(true)
    document.body.innerHTML = ''
  })

  /** Mounts the IDE over `src` and opens it. */
  async function mountIde(src = PROGRAM, filename = 'a.scm') {
    await fs.saveFile(filename, src)
    const wrapper = mount(IdeApp, { attachTo: document.body })
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
    await open(filename)
    return wrapper
  }

  /** Opens `filename` from the file drawer. */
  async function open(filename: string) {
    getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
    await flushPromises()
  }

  async function showEnvironment() {
    getByRole(document.body, 'button', { name: 'Show environment' }).click()
    await flushPromises()
  }

  function envWindow(): HTMLElement | null {
    return document.querySelector<HTMLElement>('[data-panel="env"]')
  }

  /** The window, which the test expects to be open. */
  function panel(): HTMLElement {
    const found = envWindow()
    if (found === null) throw new Error('the environment window is not open')
    return found
  }

  /** What each binding's row is called, in order. */
  function rows(): string[] {
    return queryAllByRole(panel(), 'group').map(
      (row) => row.getAttribute('aria-label') ?? '',
    )
  }

  /** Runs the file and waits for it to finish, however long that takes. */
  async function run(check: () => void) {
    getByRole(document.body, 'button', { name: 'Run' }).click()
    await vi.waitFor(check)
  }

  /** Replaces the file's text, as an edit. */
  async function edit(src: string) {
    const textarea = getByRole<HTMLTextAreaElement>(document.body, 'textbox', {
      name: 'Source code',
    })
    textarea.value = src
    textarea.dispatchEvent(new Event('input'))
    await flushPromises()
  }

  test('the button opens a window asking for a run until there has been one', async () => {
    const wrapper = await mountIde()
    try {
      expect(envWindow()).toBeNull()
      await showEnvironment()
      expect(panel().textContent).toContain(
        'Run the program to see what it defines.',
      )
    } finally {
      wrapper.unmount()
    }
  })

  test('a run draws what it defined, leaving out what struct defined', async () => {
    const wrapper = await mountIde()
    try {
      await showEnvironment()
      await run(() => {
        expect(rows()).toEqual([
          'x points to number',
          'lst points to list',
          'p points to struct',
        ])
      })
      expect(panel().textContent).toContain('x → 5')
    } finally {
      wrapper.unmount()
    }
  })

  test('it draws boxes whatever the View menu says about values', async () => {
    setValueCategory('text')
    const wrapper = await mountIde(
      '(import image)\n(define m {"a" (list 1)})\n(define c (circle 9 "solid" "red"))',
    )
    try {
      await showEnvironment()
      await run(() => {
        expect(rows()).toEqual(['m points to map', 'c points to struct'])
      })
      expect(panel().querySelectorAll('.scamper-list-row')).toHaveLength(1)
      expect(panel().querySelectorAll('canvas')).toHaveLength(1)
    } finally {
      setValueCategory('default')
      wrapper.unmount()
    }
  })

  test('an element stays in the output, also when it is in a map', async () => {
    const wrapper = await mountIde(
      '(import html)\n(define b (tag "p" "PRESS"))\n(define m {"b" b})\nb',
    )
    try {
      await showEnvironment()
      await run(() => {
        expect(rows()).toEqual(['b points to value', 'm points to map'])
      })
      expect(panel().querySelector('p')).toBeNull()
      expect(panel().textContent).toContain('b → [HTMLElement]')
      expect(panel().textContent).toContain('{"b" [HTMLElement]}')
    } finally {
      wrapper.unmount()
    }
  })

  test('the window opens on a run made while it was closed', async () => {
    const wrapper = await mountIde('(define y "hi")')
    try {
      const execute = vi.spyOn(Scamper.getInstance(), 'execute')
      getByRole(document.body, 'button', { name: 'Run' }).click()
      await vi.waitFor(() => {
        expect(execute).toHaveBeenCalled()
      })
      // Over before the window is opened, so only what was noted can show.
      const started = execute.mock.results[0]?.value as ReturnType<
        Scamper['execute']
      >
      await (
        await started
      )?.done
      await flushPromises()
      await showEnvironment()
      expect(rows()).toEqual(['y points to string'])
    } finally {
      wrapper.unmount()
    }
  })

  test('a program that does not compile leaves the last drawing up', async () => {
    const wrapper = await mountIde()
    try {
      await showEnvironment()
      await run(() => {
        expect(rows()).toHaveLength(3)
      })
      await edit('(define x')
      getByRole(document.body, 'button', { name: 'Run' }).click()
      await flushPromises()
      expect(mockEditorHandle.adapter?.getDoc()).toBe('(define x')
      expect(rows()).toHaveLength(3)
    } finally {
      wrapper.unmount()
    }
  })

  test('a program that defines nothing says so', async () => {
    const wrapper = await mountIde('(+ 1 2)')
    try {
      await showEnvironment()
      await run(() => {
        expect(panel().textContent).toContain('The last run defined nothing.')
      })
    } finally {
      wrapper.unmount()
    }
  })

  test('opening another file forgets the last run, which was of this one', async () => {
    await fs.saveFile('b.scm', '(+ 1 2)')
    const wrapper = await mountIde()
    try {
      await showEnvironment()
      await run(() => {
        expect(rows()).toHaveLength(3)
      })
      await open('b.scm')
      expect(panel().textContent).toContain(
        'Run the program to see what it defines.',
      )
    } finally {
      wrapper.unmount()
    }
  })

  test('closing the window takes it away', async () => {
    const wrapper = await mountIde()
    try {
      await showEnvironment()
      getByRole(document.body, 'button', { name: 'Close Environment' }).click()
      await flushPromises()
      expect(envWindow()).toBeNull()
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
        .getByRole('menuitem', { name: 'Environment' })
        .click()
      await flushPromises()
      expect(envWindow()).not.toBeNull()
    } finally {
      wrapper.unmount()
    }
  })
})
