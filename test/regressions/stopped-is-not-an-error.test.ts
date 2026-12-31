import { mount } from '@vue/test-utils'
import { afterEach, describe, expect, test, vi } from 'vitest'
import { defineComponent, ref, shallowRef } from 'vue'
import { useRepl } from '../../src/app/web/composables/use-repl'
import type { ResultsPaneType } from '../../src/app/web/composables/use-results-pane'
import {
  provideScamperSession,
  type ScamperSession,
} from '../../src/app/web/composables/use-scamper-session'
import * as fs from '../../src/fs'
import type { ErrorChannel, OutputChannel, Value } from '../../src/lpm'
import { ScamperError } from '../../src/lpm/error'
import { mkLoc, mkRange } from '../../src/lpm/range'
import TextRenderer from '../../src/lpm/renderers/text'
import { ErrorLocatorKey } from '../../src/lpm/renderers/vue/error-locator'
import ErrorRenderer from '../../src/lpm/renderers/vue/components/ErrorRenderer.vue'
import { initialize } from '../../src/scamper'
import { makeMockCodeMirrorEditorAdapter } from '../stubs/mock-code-mirror-editor-adapter'
import { patchSchedulerYieldForTests, sleep } from '../util'

patchSchedulerYieldForTests()
await initialize()

/**
 * A stopped run was reported as "Evaluation cancelled", a runtime error, without a word
 * on where it was. Now whoever stops a run says so, and where it was.
 */

/** Keeps what the output shows, in order. */
class Output implements OutputChannel, ErrorChannel {
  readonly log: string[] = []
  totalSends = 0

  send(v: Value) { this.totalSends++; this.log.push(TextRenderer.render(v)) }
  pushLevel() { /* sections are not what these tests are about */ }
  popLevel() { /* as above */ }
  beginStatement(source: string) { this.log.push(`> ${source}`) }
  report(e: ScamperError) {
    const calls = e.calls === undefined ? '' : ` | ${e.calls}`
    this.log.push(`${e.toString()}${calls}`)
  }
}

const LOOP = '(define loop (lambda (n) (loop (+ n 1))))'
const PROGRAM = `${LOOP}\n(display 1)\n(loop 0)\n(display 2)`

/** What the output has of `PROGRAM` once it is stopped, before the note about that. */
const SHOWN = [`> ${LOOP}`, '> (display 1)', '1', '> (loop 0)']

const unmounts: (() => void)[] = []

function open(src: string) {
  const out = new Output()
  const doc = { src }
  const onError = vi.fn()
  const onStopped = vi.fn()
  let session!: ScamperSession
  const wrapper = mount(defineComponent({
    setup() {
      const pane: ResultsPaneType = {
        display: out,
        reset: () => { out.log.length = 0 },
        settle: () => undefined,
        scrollToBottom: () => undefined,
        results: undefined,
      }
      session = provideScamperSession(shallowRef<ResultsPaneType | null>(pane), {
        editor: () => ({ ...makeMockCodeMirrorEditorAdapter(), getDoc: () => doc.src }),
        folder: () => '',
        onError,
        onStopped,
      })
      return () => null
    },
  }))
  unmounts.push(() => {
    session.stopEverything()
    wrapper.unmount()
  })
  return { out, doc, session, onError, onStopped }
}

afterEach(() => {
  unmounts.splice(0).forEach((unmount) => { unmount() })
})

describe('a run that is stopped', () => {
  test('says so, and where it was, under the statement that was running', async () => {
    const { out, session, onError, onStopped } = open(PROGRAM)
    await session.execute()
    await vi.waitFor(() => { expect(out.log).toContain('1') })
    await sleep(20)
    session.stopRun()
    expect(out.log).toEqual([
      ...SHOWN,
      'Stopped [3:1-3:8]: You stopped this run. | in (loop 0)',
    ])
    expect(onStopped).toHaveBeenCalledOnce()
    // Which is what the editor marks, and the IDE counts.
    expect(onError).not.toHaveBeenCalled()
    session.stopRun()
    expect(out.log).toHaveLength(SHOWN.length + 1)
  })

  test('for taking too long has an error with the same place', async () => {
    const { out, session, onStopped } = open(PROGRAM)
    await session.execute()
    await vi.waitFor(() => { expect(out.log).toContain('1') })
    await sleep(20)
    session.timeOutRun(5000)
    expect(out.log.slice(0, -1)).toEqual(SHOWN)
    expect(out.log.at(-1)).toMatch(
      /^Runtime error \[3:1-3:8\]: This program was still running after 5 seconds, so Autorun stopped it\. .* \| in \(loop 0\)$/,
    )
    expect(onStopped).not.toHaveBeenCalled()
  })

  test('shows the first line of a longer statement', async () => {
    const { out, session } = open(`${LOOP}\n(begin\n  (loop 0)\n  1)`)
    await session.execute()
    await sleep(50)
    session.stopRun()
    expect(out.log.at(-1)).toBe('Stopped [2:1-4:4]: You stopped this run. | in (begin …')
  })

  test('as its file is left says nothing', async () => {
    const { out, session, onStopped } = open(PROGRAM)
    await session.execute()
    await vi.waitFor(() => { expect(out.log).toContain('1') })
    session.abandonRun()
    expect(out.log.join('\n')).not.toMatch(/stopped/i)
    expect(onStopped).not.toHaveBeenCalled()
  })

  test('in a file that it imports names that file', async () => {
    const getFS = vi.spyOn(fs, 'getFS').mockReturnValue({
      fileExists: () => Promise.resolve(true),
      loadFile: () => Promise.resolve(`${LOOP}\n(loop 0)`),
    } as unknown as ReturnType<typeof fs.getFS>)
    try {
      const { out, session } = open('(import "m.scm")\n(display 1)')
      await session.execute()
      await sleep(50)
      session.stopRun()
      // Nothing of the program itself has run, so there is nothing to caption.
      expect(out.log).toEqual(['Stopped [m.scm 2:1-2:8]: You stopped this run.'])
    } finally {
      getFS.mockRestore()
    }
  })
})

describe('a run that is stopped for newer code', () => {
  test('is not mentioned if that runs', async () => {
    const { out, doc, session } = open(PROGRAM)
    await session.execute()
    await vi.waitFor(() => { expect(out.log).toContain('1') })
    doc.src = '(display 3)'
    await session.execute()
    await vi.waitFor(() => { expect(session.currentRun.value).toBeNull() })
    expect(out.log).toEqual(['> (display 3)', '3'])
  })

  test('is if that does not compile, once', async () => {
    const { out, doc, session, onStopped } = open(PROGRAM)
    await session.execute()
    await vi.waitFor(() => { expect(out.log).toContain('1') })
    await sleep(20)
    doc.src = '(display'
    await session.execute({ isAutomatic: true })
    const shown = [
      ...SHOWN,
      'Stopped [3:1-3:8]: This run stopped when the code changed. | in (loop 0)',
    ]
    expect(out.log).toEqual(shown)
    await session.execute({ isAutomatic: true })
    expect(out.log).toEqual(shown)
    expect(onStopped).not.toHaveBeenCalled()
  })
})

test('an entry of the REPL that is stopped says so, once', async () => {
  const repl = useRepl()
  await repl.open(null, '')
  try {
    await repl.submit(LOOP)
    const running = repl.submit('(loop 0)')
    await sleep(20)
    repl.interrupt()
    await running
    repl.interrupt()
    const said = repl.entries.value.at(-1)?.values
    expect(said).toHaveLength(1)
    expect(TextRenderer.render(said?.[0])).toBe('Stopped: You stopped this run.')
  } finally {
    repl.close()
  }
})

describe('the note about it', () => {
  const range = mkRange(mkLoc(3, 1, 20), mkLoc(3, 8, 27))

  test('is drawn as no error, and a click goes to the code', async () => {
    const value = new ScamperError('Stopped', 'You stopped this run.', undefined, range)
    value.calls = 'in (loop 0)'
    const locator = { isCurrent: ref(true), mark: vi.fn(), goTo: vi.fn() }
    const wrapper = mount(ErrorRenderer, {
      props: { value },
      global: { provide: { [ErrorLocatorKey as symbol]: locator } },
    })
    try {
      expect(wrapper.find('.error').classes()).toContain('is-stop')
      expect(wrapper.find('.error-origin').text()).toBe('line 3')
      expect(wrapper.text()).not.toMatch(/error/i)
      await wrapper.find('button').trigger('click')
      expect(locator.goTo).toHaveBeenCalledExactlyOnceWith(range)
    } finally {
      wrapper.unmount()
    }
  })

  test('leaves an error as it is', () => {
    const wrapper = mount(ErrorRenderer, {
      props: { value: new ScamperError('Runtime', 'boom', undefined, range) },
    })
    try {
      expect(wrapper.find('.error').classes()).not.toContain('is-stop')
      expect(wrapper.find('.error-origin').text()).toBe('Runtime error · line 3, column 1')
    } finally {
      wrapper.unmount()
    }
  })
})
