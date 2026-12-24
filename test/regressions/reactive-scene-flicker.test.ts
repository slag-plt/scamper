// Regression (#724): a reactive animation flickered. `draw` cleared the canvas
// on screen and then spawned the view as a fiber -- and a fiber cannot finish
// inside the frame that started it, since the scheduler yields to the event
// loop before stepping it. So every frame put a cleared canvas on screen and
// painted it only after the browser had composited the blank one.
//
// The invariant here is that the canvas on screen is never cleared with
// nothing drawn on it: a view returns a whole scene, and it is painted in one
// step. (The component then was `reactive-canvas`, whose view painted.)
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import * as L from '../../src/lpm'
import { drawing_solidSquare } from '../../src/js/image/drawing'
import { reactive_onTimer, reactive_reactiveScene } from '../../src/js/reactive'
import {
  clearRun,
  runFiberAt as runHeldFiberAt,
  runFibers as runHeldFibers,
  stubRun,
  type Fiber,
} from '../reactive-run'

/** The 2d calls made on `canvas`, in order, as recorded by vitest-canvas-mock. */
function calls(canvas: HTMLCanvasElement): string[] {
  const ctx = canvas.getContext('2d') as unknown as {
    __getEvents: () => { type: string }[]
  }
  return ctx.__getEvents().map((e) => e.type)
}

/** What painting the scene below calls, once. */
const FRAME = ['save', 'fillRect', 'restore']

describe('a reactive scene does not flicker', () => {
  let fibers: Fiber[]
  let frames: FrameRequestCallback[]
  let run: AbortController

  /** A 100 by 50 scene with one square in it, so a frame is visible in the record. */
  const scene = L.mkStruct('scene', ['width', 'height', 'placements'], [
    100, 50,
    L.mkList(L.mkStruct('image-at', ['x', 'y', 'image'], [0, 0, drawing_solidSquare(10, 'red')])),
  ])

  const view = () => scene
  /** The update: a new state every message, so the next frame has work to do. */
  const update = (_msg: L.Value, st: L.Value) => (st as number) + 1

  /** Fires the frame the component asked for, and returns nothing drawn yet. */
  function runFrame(): void {
    const frame = L.shiftRequired(frames, 'an animation frame')
    frame(performance.now())
  }

  /** Runs every fiber spawned so far, as the scheduler eventually would. */
  function runFibers(): void {
    runHeldFibers(fibers)
  }

  /** Runs just the fiber at `index`, leaving the rest in flight. */
  function runFiberAt(index: number): void {
    runHeldFiberAt(fibers, index)
  }

  beforeEach(() => {
    fibers = []
    frames = []
    run = stubRun(fibers)
    vi.stubGlobal('requestAnimationFrame', (cb: FrameRequestCallback) => {
      frames.push(cb)
      return frames.length
    })
  })

  afterEach(() => {
    vi.unstubAllGlobals()
    vi.useRealTimers()
    clearRun()
  })

  test('the canvas on screen is untouched while a frame is in flight', () => {
    const canvas = reactive_reactiveScene(0, view, update)

    runFrame()

    // The view has been spawned but not run: nothing has been painted, so the
    // canvas on screen must not have been cleared either.
    expect(fibers).toHaveLength(1)
    expect(calls(canvas)).toEqual([])
  })

  test('a finished frame reaches the screen in one step', () => {
    const canvas = reactive_reactiveScene(0, view, update)

    runFrame()
    runFibers()

    // Giving the canvas the scene's size is what clears it this first time.
    expect([canvas.width, canvas.height]).toEqual([100, 50])
    expect(calls(canvas)).toEqual(FRAME)
  })

  test('the frame on screen stays there while the next one is drawn', () => {
    // Only the interval: faking requestAnimationFrame too would take the draw
    // loop away from the stub above, which is what drives the frames here.
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const canvas = reactive_reactiveScene(
      0,
      view,
      update,
      reactive_onTimer(10),
    )

    // One whole frame, on screen.
    runFrame()
    runFibers()
    const onScreen = calls(canvas)

    // A tick of the timer, so the next frame has a new state to draw.
    vi.advanceTimersByTime(10)
    runFibers()
    runFrame()

    // The second view is in flight. The first frame is still what the student
    // is looking at, so nothing more may have happened to the canvas on screen.
    expect(fibers).toHaveLength(1)
    expect(calls(canvas)).toEqual(onScreen)

    runFibers()
    expect(calls(canvas)).toEqual([...onScreen, 'clearRect', ...FRAME])
  })

  // The contention case: a view that needs longer than one frame. It costs
  // frame *rate* and nothing else: the last scene stays up, and no second view
  // piles up behind the one still running.
  test('a view that outlives its frame costs frame rate, not the picture', () => {
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const canvas = reactive_reactiveScene(
      0,
      view,
      update,
      reactive_onTimer(10),
    )

    // One whole frame, on screen.
    runFrame()
    runFibers()
    const onScreen = calls(canvas)

    // A tick, then a frame whose view is left running.
    vi.advanceTimersByTime(10)
    runFibers()
    runFrame()
    expect(fibers).toHaveLength(1)

    // Five more frames come and go while that view is still going.
    for (let i = 0; i < 5; i++) {
      runFrame()
    }

    // Still the one view -- frames do not pile up behind it -- and the whole
    // frame from before is still what is on screen.
    expect(fibers).toHaveLength(1)
    expect(calls(canvas)).toEqual(onScreen)

    // It finishes, and exactly one new frame reaches the screen.
    runFibers()
    expect(calls(canvas)).toEqual([...onScreen, 'clearRect', ...FRAME])
  })

  // The error itself goes to the output pane, and the animation stops rather
  // than spinning on a view that cannot run.
  test.each([
    ['fails', () => { throw new L.ScamperError('Runtime', 'the view gave up') }],
    ['returns no scene', () => drawing_solidSquare(10, 'red')],
  ])('a view that %s leaves the last scene up and stops the animation', (_what, bad) => {
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const canvas = reactive_reactiveScene(
      0,
      (st: L.Value): L.Value => (st === 0 ? view : bad)(),
      update,
      reactive_onTimer(10),
    )

    runFrame()
    runFibers()
    vi.advanceTimersByTime(10)
    runFibers()
    runFrame()
    runFibers()
    expect(calls(canvas)).toEqual(FRAME)

    // Stopped: the frame already requested starts no view, and the draw loop
    // asks for no further ones.
    runFrame()
    expect(fibers).toEqual([])
    expect(frames).toEqual([])
  })

  // A spawned fiber is not a child of its run, so a cancel does not reach a view
  // that is still running -- it finishes regardless.
  test('a frame finishing after the program was stopped is dropped', () => {
    const canvas = reactive_reactiveScene(0, view, update)

    runFrame()
    run.abort()
    runFibers()

    expect(calls(canvas)).toEqual([])
  })

  // The same as above, one step later: the scene is made but not yet painted.
  test('nor is one painted that was made before the program was stopped', () => {
    const canvas = reactive_reactiveScene(0, view, update)

    runFrame()
    runFiberAt(0)
    run.abort()
    runFibers()

    expect(calls(canvas)).toEqual([])
  })

  // An *update* error also stops the component, but a scene that is finished is
  // still worth showing: the student gets their picture and the error.
  test('a frame finishing after an update error is still shown', () => {
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const failing = () => {
      throw new L.ScamperError('Runtime', 'the update gave up')
    }
    const canvas = reactive_reactiveScene(
      0,
      view,
      failing,
      reactive_onTimer(10),
    )

    // A view in flight, with an update queued behind it.
    runFrame()
    vi.advanceTimersByTime(10)
    expect(fibers).toHaveLength(2)

    // The update fails while the view is still drawing.
    runFiberAt(1)
    expect(calls(canvas)).toEqual([])

    // The view finishes, and its frame still reaches the screen.
    runFibers()
    expect(calls(canvas)).toEqual(FRAME)
  })
})
