import { flushPromises, mount } from '@vue/test-utils'
import {
  findByRole,
  getByRole,
  queryByRole,
  within,
} from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import Scamper, { initialize } from '../../../src/scamper'
import { setLiveEvaluation } from '../../../src/app/web/run-prefs'
import { MockFileSystem } from '../../stubs/mock-file-system'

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

// The Debug Console: what `probe` prints, in a panel of its own (#784).
describe('the debug console', () => {
  let fs: MockFileSystem

  beforeEach(() => {
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
    // The layout is kept, and a test should not depend on the one before it.
    localStorage.clear()
    // Runs happen when a test says so, not when a file opens.
    setLiveEvaluation(false)
  })

  afterEach(() => {
    vi.restoreAllMocks()
    setLiveEvaluation(true)
    document.body.innerHTML = ''
  })

  /** Mounts the IDE with `src` open. */
  async function mountIde(src: string) {
    await fs.saveFile('a.scm', src)
    const wrapper = mount(IdeApp, { attachTo: document.body })
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
    await open('a.scm')
    return wrapper
  }

  async function open(filename: string) {
    getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
    await flushPromises()
  }

  async function pickFromView(name: string) {
    getByRole(document.body, 'menuitem', { name: 'View' }).click()
    await flushPromises()
    within(getByRole(document.body, 'menu'))
      .getByRole('menuitem', { name })
      .click()
    await flushPromises()
  }

  /** Runs the file, and waits until it is done and what it probed is drawn. */
  async function run() {
    const execute = vi.spyOn(Scamper.getInstance(), 'execute')
    getByRole(document.body, 'button', { name: 'Run' }).click()
    await vi.waitFor(() => {
      expect(execute).toHaveBeenCalledOnce()
    })
    const started = execute.mock.results[0].value as ReturnType<
      Scamper['execute']
    >
    await (await started)?.done
    execute.mockRestore()
    await new Promise(requestAnimationFrame)
    await flushPromises()
  }

  /** The console's entries, or null while it is closed. */
  function entries(): string[] | null {
    // Behind the output's tab it is hidden, so not by its role alone.
    const log = queryByRole(document.body, 'log', {
      name: 'Debug console',
      hidden: true,
    })
    if (log === null) return null
    return [...log.querySelectorAll('.debug-entry')].map((el) => el.textContent)
  }

  function tab(name: string): HTMLElement {
    return getByRole(document.body, 'tab', { name })
  }

  test('a run that probes adds its tab, and leaves the output in front', async () => {
    const wrapper = await mountIde('(+ 1 (probe (* 2 3)))')
    try {
      expect(entries()).toBeNull()
      await run()
      expect(entries()).toEqual(['6'])
      expect(tab('Output').getAttribute('aria-selected')).toBe('true')
      expect(tab('Debug Console').getAttribute('aria-selected')).toBe('false')
    } finally {
      wrapper.unmount()
    }
  })

  // Pressing Run brings the output forward by itself; a live run does not.
  test('a live run leaves the output in front too', async () => {
    setLiveEvaluation(true)
    const wrapper = await mountIde('(probe "live")')
    try {
      await vi.waitFor(() => {
        expect(entries()).toEqual(['"live"'])
      })
      expect(tab('Output').getAttribute('aria-selected')).toBe('true')
    } finally {
      wrapper.unmount()
    }
  })

  test('each run starts it afresh', async () => {
    const wrapper = await mountIde('(probe "only")')
    try {
      for (let i = 0; i < 2; i++) {
        await run()
        expect(entries()).toEqual(['"only"'])
      }
    } finally {
      wrapper.unmount()
    }
  })

  test('the View menu opens it in front, saying what fills it', async () => {
    const wrapper = await mountIde('(+ 1 2)')
    try {
      await pickFromView('Debug Console')
      expect(entries()).toEqual([])
      expect(tab('Debug Console').getAttribute('aria-selected')).toBe('true')
      expect(getByRole(document.body, 'log').textContent).toContain(
        'Wrap part of your program in (probe ...)',
      )
    } finally {
      wrapper.unmount()
    }
  })

  test('closed, it stays closed for this file, and opens for the next', async () => {
    await fs.saveFile('b.scm', '(probe "b")')
    const wrapper = await mountIde('(probe "a")')
    try {
      await run()
      expect(entries()).toEqual(['"a"'])
      getByRole(document.body, 'button', { name: 'Close Debug Console' }).click()
      await flushPromises()
      expect(entries()).toBeNull()

      await run()
      expect(entries()).toBeNull()
      // It has still been collecting.
      await pickFromView('Debug Console')
      expect(entries()).toEqual(['"a"'])

      getByRole(document.body, 'button', { name: 'Close Debug Console' }).click()
      await open('b.scm')
      await run()
      expect(entries()).toEqual(['"b"'])
    } finally {
      wrapper.unmount()
    }
  })
})
