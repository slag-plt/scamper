/* eslint-disable vue/one-component-per-file -- inline host wrappers for provide/inject tests */
import { defineComponent, shallowRef } from 'vue'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, describe, expect, test, vi } from 'vitest'
import { Env, type ErrorChannel, LoggingChannel, ScamperError } from '../../../src/lpm'
import Scamper, { initialize, type DisplayRequest } from '../../../src/scamper'
import type { EditorAccessor } from '../../../src/app/web/composables/editor-context'
import IdeHeader from '../../../src/app/web/components/IdeHeader.vue'
import {
  provideScamperSession,
  type ScamperSession,
  type ScamperSessionOptions,
} from '../../../src/app/web/composables/use-scamper-session'
import type { ResultsPaneType } from '../../../src/app/web/composables/use-results-pane'
import { makeMockCodeMirrorEditorAdapter } from '../../stubs/mock-code-mirror-editor-adapter'
import { required } from '../../dom'

await initialize()

interface MockRun extends DisplayRequest {
  resolve(): void
}

function makeMockRun(id: string, tracing = false): MockRun {
  let resolve!: (env: Env) => void
  const done = new Promise<Env>((r) => {
    resolve = r
  })
  return {
    id,
    tracing,
    done,
    // A finished run leaves a top level; an empty one will do here.
    resolve: () => {
      resolve(Env.empty)
    },
  }
}

/** Mimics Scamper.execute returning a DisplayRun handle. */
function mockExecute(scamper: Scamper) {
  return vi.spyOn(scamper, 'execute').mockImplementation(({ onStart }) => {
    onStart?.()
    return Promise.resolve(makeMockRun(crypto.randomUUID()))
  })
}

function makePane(): ResultsPaneType {
  const ch = new LoggingChannel(false, false)
  return {
    display: ch,
    reset: vi.fn(),
    settle: vi.fn(),
    scrollToBottom: vi.fn(),
    results: undefined,
  }
}

function mountSession(
  options: Omit<ScamperSessionOptions, 'editor' | 'folder'> = {},
  pane: ResultsPaneType | null = makePane(),
  getDoc?: () => string,
): ScamperSession {
  let session!: ScamperSession
  const editor: EditorAccessor = () =>
    ({ ...makeMockCodeMirrorEditorAdapter(), ...(getDoc && { getDoc }) })

  const Host = defineComponent({
    setup() {
      const paneRef = shallowRef<ResultsPaneType | null>(pane)
      session = provideScamperSession(paneRef, { ...options, editor, folder: () => '' })
      return () => null
    },
    template: '<div/>',
  })

  mount(Host)
  return session
}

describe('useScamperSession', () => {
  afterEach(() => {
    vi.restoreAllMocks()
  })

  test('execute stops the previous display task before scheduling', async () => {
    const scamper = Scamper.getInstance()
    const cancel = vi.spyOn(scamper, 'cancel')
    const runs: MockRun[] = []
    vi.spyOn(scamper, 'execute').mockImplementation(() => {
      const run = makeMockRun(crypto.randomUUID())
      runs.push(run)
      return Promise.resolve(run)
    })

    const session = mountSession()

    await session.execute()
    const firstId = session.currentRun.value
    await session.execute()

    expect(firstId).not.toBeNull()
    expect(cancel).toHaveBeenCalledWith(firstId)
    expect(runs).toHaveLength(2)
    expect(session.currentRun.value).not.toBe(firstId)
  })

  test('stopRun cancels the display task', async () => {
    const scamper = Scamper.getInstance()
    const cancel = vi.spyOn(scamper, 'cancel')
    mockExecute(scamper)

    const session = mountSession()
    await session.execute()
    const runId = session.currentRun.value
    session.stopRun()

    expect(runId).not.toBeNull()
    expect(cancel).toHaveBeenCalledWith(runId)
    expect(session.currentRun.value).toBeNull()
  })

  test('done clears currentRun when display task completes', async () => {
    const scamper = Scamper.getInstance()
    let lastRun: MockRun | undefined
    vi.spyOn(scamper, 'execute').mockImplementation(() => {
      lastRun = makeMockRun(crypto.randomUUID())
      return Promise.resolve(lastRun)
    })

    const session = mountSession()
    await session.execute()
    expect(session.currentRun.value).not.toBeNull()
    if (!lastRun) {
      expect.fail()
    }
    lastRun.resolve()
    await flushPromises()
    expect(session.currentRun.value).toBeNull()
  })

  test('execute clears currentRun when compile fails', async () => {
    const scamper = Scamper.getInstance()
    vi.spyOn(scamper, 'execute').mockResolvedValue(null)

    const session = mountSession()
    await session.execute()

    expect(session.currentRun.value).toBeNull()
  })

  test('stale done does not clear a newer run', async () => {
    const scamper = Scamper.getInstance()
    const runs: MockRun[] = []
    vi.spyOn(scamper, 'execute').mockImplementation(() => {
      const run = makeMockRun(crypto.randomUUID())
      runs.push(run)
      return Promise.resolve(run)
    })

    const session = mountSession()
    await session.execute()
    const firstId = session.currentRun.value
    await session.execute()
    const secondId = session.currentRun.value

    expect(firstId).not.toBeNull()
    expect(secondId).not.toBeNull()
    expect(firstId).not.toBe(secondId)

    const firstRun = runs[0]
    const secondRun = runs[1]
    expect(firstRun).toBeDefined()
    expect(secondRun).toBeDefined()

    firstRun.resolve()
    await flushPromises()
    expect(session.currentRun.value).toBe(secondId)

    secondRun.resolve()
    await flushPromises()
    expect(session.currentRun.value).toBeNull()
  })

  test('execute is a no-op when the results pane is unavailable', async () => {
    const scamper = Scamper.getInstance()
    const execute = vi.spyOn(scamper, 'execute')
    const onRunScheduled = vi.fn()

    const session = mountSession({ onRunScheduled }, null)
    await session.execute()

    expect(execute).not.toHaveBeenCalled()
    expect(onRunScheduled).not.toHaveBeenCalled()
  })

  test('onRunScheduled is called when execute is scheduled', async () => {
    const scamper = Scamper.getInstance()
    mockExecute(scamper)
    const onRunScheduled = vi.fn()

    const session = mountSession({ onRunScheduled })
    await session.execute()

    expect(onRunScheduled).toHaveBeenCalledExactlyOnceWith('1')
  })

  test('each error reaches the output, and is passed on with what was run', async () => {
    const pane = makePane()
    const report = vi.spyOn(required(pane.display, 'a display'), 'report')
    const calls: string[] = []
    const session = mountSession(
      {
        onReset: () => calls.push('reset'),
        onError: (src, e) => calls.push(`${src}: ${e.message}`),
      },
      pane,
    )
    const error = new ScamperError('Runtime', 'boom')
    vi.spyOn(Scamper.getInstance(), 'execute').mockImplementation(({ err, onStart }) => {
      onStart?.()
      err.report(error)
      return Promise.resolve(makeMockRun('task-1'))
    })
    await session.execute()
    expect(report).toHaveBeenCalledExactlyOnceWith(error)
    expect(calls).toEqual(['reset', '1: boom'])
  })

  test('a callback that fails after the output is taken away is not reported', async () => {
    const onError = vi.fn()
    const pane = makePane()
    const report = vi.spyOn(required(pane.display, 'a display'), 'report')
    const session = mountSession({ onError }, pane)
    const channels: ErrorChannel[] = []
    vi.spyOn(Scamper.getInstance(), 'execute').mockImplementation(({ err, onStart }) => {
      onStart?.()
      channels.push(err)
      return Promise.resolve(makeMockRun(crypto.randomUUID()))
    })
    await session.execute()
    await session.execute()
    channels[0].report(new ScamperError('Runtime', 'late'))
    expect(onError).not.toHaveBeenCalled()
    expect(report).not.toHaveBeenCalled()
    // Its own callbacks may still fail once a run is over.
    channels[1].report(new ScamperError('Runtime', 'own'))
    expect(onError).toHaveBeenCalledOnce()
    session.resetOutput()
    channels[1].report(new ScamperError('Runtime', 'after another file was opened'))
    expect(report).toHaveBeenCalledOnce()
  })

  test('nor is what one probes, which is passed on until then (#784)', async () => {
    const onProbe = vi.fn()
    const session = mountSession({ onProbe })
    const execute = vi
      .spyOn(Scamper.getInstance(), 'execute')
      .mockImplementation(() =>
        Promise.resolve(makeMockRun(crypto.randomUUID())),
      )
    await session.execute()
    const debug = execute.mock.calls[0][0].debug
    debug?.('in time')
    session.resetOutput()
    debug?.('late')
    expect(onProbe).toHaveBeenCalledExactlyOnceWith('in time')
  })

  describe('code that does not compile', () => {
    const SYNTAX_ERROR = new ScamperError('Parser', 'unfinished')

    /**
     * Stands in for `Scamper.execute`. Of what `code` gives, an 'unfinished import' is a
     * program that compiles, and cannot run since a file that it imports does not.
     */
    function mountWith(code: () => 'program' | 'unfinished' | 'unfinished import') {
      vi.spyOn(Scamper.getInstance(), 'execute').mockImplementation(({ err, onStart }) => {
        const run = makeMockRun(crypto.randomUUID())
        if (code() === 'program') onStart?.()
        else err.report(SYNTAX_ERROR)
        run.resolve()
        return Promise.resolve(code() === 'unfinished' ? null : run)
      })
      const pane = { ...makePane(), reset: vi.fn() }
      const report = vi.spyOn(required(pane.display, 'a display'), 'report')
      const onReset = vi.fn()
      const onError = vi.fn()
      const onRunSettled = vi.fn()
      const session = mountSession({ onReset, onError, onRunSettled }, pane)
      return { session, reset: pane.reset, report, onReset, onError, onRunSettled }
    }

    test.each(['unfinished', 'unfinished import'] as const)(
      'leaves the output of the last program: %s', async (broken) => {
        let code: 'program' | typeof broken = 'program'
        const { session, reset, report, onReset, onError, onRunSettled } = mountWith(() => code)
        const run = async (options?: { isAutomatic: boolean }) => {
          await session.execute(options)
          await flushPromises()
        }
        await run()
        expect(session.failure.value).toBeNull()
        expect(onRunSettled).toHaveBeenLastCalledWith('1', Env.empty)

        code = broken
        await run({ isAutomatic: true })
        expect(session.failure.value).toEqual({ isAsked: false, hasRun: true })
        await run()
        expect(session.failure.value).toEqual({ isAsked: true, hasRun: true })
        // It is still what they had asked for.
        await run({ isAutomatic: true })
        expect(session.failure.value).toEqual({ isAsked: true, hasRun: true })

        expect(onRunSettled).toHaveBeenLastCalledWith('1')
        expect(session.currentRun.value).toBeNull()
        expect(reset).toHaveBeenCalledOnce()
        expect(onReset).toHaveBeenCalledOnce()
        // The Code Problems pane has it.
        expect(report).not.toHaveBeenCalled()
        expect(onError).not.toHaveBeenCalled()

        code = 'program'
        await run({ isAutomatic: true })
        expect(reset).toHaveBeenCalledTimes(2)
        expect(session.failure.value).toBeNull()
      })

    test('has no output to leave in a file that was just opened', async () => {
      let code: 'program' | 'unfinished' = 'program'
      const { session } = mountWith(() => code)
      await session.execute()
      session.resetOutput()
      code = 'unfinished'
      await session.execute({ isAutomatic: true })
      expect(session.failure.value).toEqual({ isAsked: false, hasRun: false })
      session.resetOutput()
      expect(session.failure.value).toBeNull()
    })

    test('says nothing once the run is stopped, or its file left', async () => {
      const { session, onRunSettled } = mountWith(() => 'unfinished')
      for (const leave of [session.resetOutput, session.stopRun]) {
        const run = session.execute()
        leave()
        await run
      }
      expect(session.failure.value).toBeNull()
      expect(onRunSettled).not.toHaveBeenCalled()
    })
  })

  test('an imported file that fails as it runs is an error in the output', async () => {
    const pane = { ...makePane(), reset: vi.fn() }
    const report = vi.spyOn(required(pane.display, 'a display'), 'report')
    const session = mountSession({}, pane)
    const error = new ScamperError('Runtime', 'boom', 'm.scm')
    vi.spyOn(Scamper.getInstance(), 'execute').mockImplementation(({ err }) => {
      err.report(error)
      const run = makeMockRun('task-1')
      run.resolve()
      return Promise.resolve(run)
    })
    await session.execute()
    await flushPromises()
    expect(pane.reset).toHaveBeenCalledOnce()
    expect(report).toHaveBeenCalledExactlyOnceWith(error)
    expect(session.failure.value).toBeNull()
  })

  test('of two runs at once, only the newer one is shown', async () => {
    const pane = makePane()
    const send = vi.spyOn(required(pane.display, 'a display'), 'send')
    const onRunScheduled = vi.fn()
    let text = '"older"'
    const session = mountSession({ onRunScheduled }, pane, () => text)
    const older = session.execute({ isAutomatic: true })
    text = '"newer"'
    await Promise.all([older, session.execute()])
    await vi.waitFor(() => { expect(session.currentRun.value).toBeNull() })
    expect(send.mock.calls.map(([value]) => value)).toEqual(['newer'])
    expect(onRunScheduled).toHaveBeenCalledExactlyOnceWith('"newer"')
  })

  test('execute sets currentRun from returned handle', async () => {
    const scamper = Scamper.getInstance()
    const session = mountSession()
    vi.spyOn(scamper, 'execute').mockResolvedValue(makeMockRun('task-1'))

    await session.execute()
    expect(session.currentRun.value).toBe('task-1')
  })

  test('isTracing reflects trace mode only, not normal run', async () => {
    const scamper = Scamper.getInstance()
    vi.spyOn(scamper, 'execute').mockImplementation(({ isTracing }) => {
      return Promise.resolve(
        makeMockRun(crypto.randomUUID(), isTracing ?? false),
      )
    })

    const session = mountSession()
    await session.execute()
    expect(session.isTracing.value).toBe(false)

    await session.execute({ tracing: true })
    expect(session.isTracing.value).toBe(true)

    await session.execute()
    expect(session.isTracing.value).toBe(false)
  })

  test('isTracing clears when display task completes or is stopped', async () => {
    const scamper = Scamper.getInstance()
    let lastRun: MockRun | undefined
    vi.spyOn(scamper, 'execute').mockImplementation(({ isTracing }) => {
      lastRun = makeMockRun(crypto.randomUUID(), isTracing ?? false)
      return Promise.resolve(lastRun)
    })

    const session = mountSession()
    await session.execute({ tracing: true })
    expect(session.isTracing.value).toBe(true)
    expect(lastRun).toBeDefined()

    if (!lastRun) {
      expect.fail()
    }
    lastRun.resolve()
    await flushPromises()
    expect(session.isTracing.value).toBe(false)

    await session.execute({ tracing: true })
    session.stopRun()
    expect(session.isTracing.value).toBe(false)
  })

  test('IdeHeader unwraps currentRun ref for run/stop UI', async () => {
    const scamper = Scamper.getInstance()
    mockExecute(scamper)

    const Host = defineComponent({
      components: { IdeHeader },
      setup() {
        const paneRef = shallowRef<ResultsPaneType | null>(makePane())
        const editor: EditorAccessor = () => makeMockCodeMirrorEditorAdapter()
        provideScamperSession(paneRef, { editor, folder: () => '' })
      },
      template: "<IdeHeader currentFile='null' />",
    })

    const wrapper = mount(Host)
    // The word on the main half follows live evaluation ("Autorun" while it is
    // on), so the class is the stable handle; Stop is the one that is labelled.
    const showsRun = () =>
      wrapper.find('.run-main:not([aria-label="Stop"])').exists()

    expect(showsRun()).toBe(true)
    expect(wrapper.find('[aria-label="Stop"]').exists()).toBe(false)

    await wrapper.find('.run-main').trigger('click')
    expect(wrapper.find('[aria-label="Stop"]').exists()).toBe(true)
    expect(showsRun()).toBe(false)
  })

  test('IdeHeader shows Run after display task completes', async () => {
    const scamper = Scamper.getInstance()
    let lastRun: MockRun | undefined
    vi.spyOn(scamper, 'execute').mockImplementation(() => {
      lastRun = makeMockRun(crypto.randomUUID())
      return Promise.resolve(lastRun)
    })

    const Host = defineComponent({
      components: { IdeHeader },
      setup() {
        const paneRef = shallowRef<ResultsPaneType | null>(makePane())
        const editor: EditorAccessor = () => makeMockCodeMirrorEditorAdapter()
        provideScamperSession(paneRef, { editor, folder: () => '' })
      },
      template: "<IdeHeader currentFile='null' />",
    })

    const wrapper = mount(Host)
    const showsRun = () =>
      wrapper.find('.run-main:not([aria-label="Stop"])').exists()

    await wrapper.find('.run-main').trigger('click')
    expect(wrapper.find('[aria-label="Stop"]').exists()).toBe(true)
    expect(lastRun).toBeDefined()

    if (!lastRun) {
      expect.fail()
    }
    lastRun.resolve()
    await flushPromises()
    await wrapper.vm.$nextTick()

    expect(showsRun()).toBe(true)
    expect(wrapper.find('[aria-label="Stop"]').exists()).toBe(false)
  })
})
