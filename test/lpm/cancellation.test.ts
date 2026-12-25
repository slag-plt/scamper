import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import type { ReactiveElement } from '../../src/js/reactive'
import { setRunResolver, Value } from '../../src/lpm'
import { html_button, html_onKeydown } from '../../src/js/html/index.js'
import { reactive_onMouseClick, reactive_onTimer } from '../../src/js/reactive/index.js'
import { reactiveSceneCanvas } from '../reactive-run'

// Re-running (or stopping) a program aborts its run's AbortSignal, and every
// long-lived event handler captures that signal at registration to tear itself
// down. These tests drive the library handlers with a fake `spawn` (so no
// Scamper program is needed) and a controllable signal, then abort and check the
// handler no longer fires -- i.e. the previous run's callbacks don't leak.

/** The little of a ReactiveElement that a subscription touches. */
type FakeElement = Pick<ReactiveElement, 'update' | 'draw' | 'getElement'>

let controller: AbortController
let spawned: Value[][]

beforeEach(() => {
  controller = new AbortController()
  spawned = []
  // One fake run. Record spawns; drive the frame loop by reporting #t from
  // each callback.
  setRunResolver(() => ({
    spawn: (_fn, args, onComplete) => {
      spawned.push(args)
      onComplete?.(true, false)
    },
    signal: controller.signal,
    folder: '',
  }))
})

afterEach(() => {
  controller.abort() // remove any listeners this test left on window/document
  vi.restoreAllMocks()
})

describe('run cancellation', () => {
  test('on-keydown! stops firing after the run is aborted', () => {
    html_onKeydown(() => undefined)
    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'a' }))
    expect(spawned.map((args) => args[0])).toEqual(['a'])

    controller.abort()
    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'b' }))
    // The 'b' keydown must not spawn: the listener was removed on abort.
    expect(spawned.map((args) => args[0])).toEqual(['a'])
  })

  test('button stops firing after the run is aborted', () => {
    const b = html_button('Click me', () => undefined)
    b.dispatchEvent(new MouseEvent('click'))
    expect(spawned.length).toBe(1)

    controller.abort()
    b.dispatchEvent(new MouseEvent('click'))
    expect(spawned.length).toBe(1)
  })

  test('on-timer clears its interval when the run is aborted', () => {
    vi.useFakeTimers()
    const updates: Value[] = []
    const react: FakeElement = {
      update: (msg: Value) => updates.push(msg),
      draw: () => undefined,
      getElement: () => document.createElement('div'),
    }
    reactive_onTimer(50).register(react)

    vi.advanceTimersByTime(120) // ~2 ticks
    const before = updates.length
    expect(before).toBeGreaterThanOrEqual(2)

    controller.abort()
    vi.advanceTimersByTime(200)
    // No further ticks: the interval was cleared on abort.
    expect(updates.length).toBe(before)
    vi.useRealTimers()
  })

  test('reactive-scene stops drawing and hearing clicks after the run is aborted', () => {
    const pending: FrameRequestCallback[] = []
    vi.spyOn(window, 'requestAnimationFrame').mockImplementation((cb) => {
      pending.push(cb)
      return pending.length
    })
    const canvas = reactiveSceneCanvas(
      0, () => undefined, () => 0, reactive_onMouseClick(),
    )

    pending.shift()?.(0)
    canvas.dispatchEvent(new MouseEvent('click'))
    // A view, its painting and an update, and the loop has asked for its next
    // frame.
    expect(spawned).toHaveLength(3)
    expect(pending).toHaveLength(1)

    controller.abort()
    pending.shift()?.(1)
    canvas.dispatchEvent(new MouseEvent('click'))
    expect(spawned).toHaveLength(3)
    expect(pending).toEqual([])
  })
})
