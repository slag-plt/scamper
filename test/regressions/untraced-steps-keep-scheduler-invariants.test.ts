import { afterEach, describe, expect, test, vi } from 'vitest'
import { Scheduler } from '../../src/lpm/scheduler'
import {
  frameCompletedStep,
  minorStep,
  StepResult,
  traceStep,
} from '../../src/lpm/fiber'
import { ScamperError } from '../../src/lpm'
import { FiberTraceStepper } from '../../src/lpm/raiser'
import * as U from '../../src/lpm/util'
import {
  makeTask,
  makeTestFiber,
  MockFiber,
  patchSchedulerYieldForTests,
  sleep,
  StepTrackedFiber,
  TestTask,
  trackFiberSteps,
  waitForSteps,
} from '../util'

patchSchedulerYieldForTests()

// https://github.com/slag-plt/scamper/issues/791
//
// A run nobody is tracing settles a call, `if`, `let` or statement end without
// awaiting `processStepResult`, so a quantum can now pass without one `await`.
// Each test here pins something the await used to provide, or that a quantum
// must keep providing without it. Everything counts rather than times, as
// tco-frame-depth (#316) does.

afterEach(() => {
  vi.restoreAllMocks()
})

/** A never-ending fiber whose every step returns `result`. */
function looping(result: StepResult | (() => StepResult)): MockFiber {
  const fiber = new MockFiber()
  fiber.stepImpl = typeof result === 'function' ? result : () => result
  return fiber
}

describe('the quantum', () => {
  test('a run of major steps still gives the event loop its turn', async () => {
    const sched = new Scheduler()
    const fiber = looping(traceStep)
    sched.schedule(makeTask(fiber))
    await waitForSteps(fiber, 50)
    // A timer is a macrotask: it fires only if the loop yields between quanta.
    const atTimer = await new Promise<number>((resolve) =>
      setTimeout(() => {
        resolve(fiber.stepCallCount)
      }, 0),
    )
    await waitForSteps(fiber, atTimer + 50)
    sched.pauseExecution()
    expect(fiber.stepCallCount).toBeGreaterThan(atTimer)
  })

  /**
   * How many clock reads separate each step from the one before it, on a run
   * whose every step returns `result`.
   */
  async function clockReadsBetweenSteps(result: StepResult): Promise<number[]> {
    const now = vi.spyOn(performance, 'now')
    const reads: number[] = []
    const sched = new Scheduler()
    const fiber = looping(() => {
      reads.push(now.mock.calls.length)
      return result
    })
    sched.schedule(makeTask(fiber))
    await waitForSteps(fiber, 1000)
    sched.pauseExecution()
    return reads.slice(1).map((r, i) => r - reads[i])
  }

  test('the clock is read after every major step, which may have applied a native', async () => {
    const gaps = await clockReadsBetweenSteps(traceStep)
    expect(gaps.every((g) => g >= 1)).toBe(true)
  })

  test('but not after a minor step, or one that only ended a frame', async () => {
    for (const result of [minorStep, frameCompletedStep]) {
      const gaps = await clockReadsBetweenSteps(result)
      // Batched: one read per OPS_PER_CLOCK_CHECK steps, give or take a quantum.
      expect(gaps.filter((g) => g === 0).length).toBeGreaterThan(gaps.length / 2)
    }
  })
})

describe('the microtask boundary after a send (#515)', () => {
  /**
   * Runs `task` until it has sent `sends` values, recording, for each send,
   * whether a microtask queued from inside it ran before the fiber's next step.
   */
  async function boundaryAfterEachSend(
    fiber: StepTrackedFiber,
    task: TestTask,
    sends: number,
  ): Promise<boolean[]> {
    const sched = new Scheduler()
    const landed: boolean[] = []
    vi.spyOn(task.ch, 'send').mockImplementation(() => {
      const atSend = fiber.stepCallCount
      queueMicrotask(() => {
        landed.push(fiber.stepCallCount === atSend)
      })
    })
    sched.schedule(task)
    await vi.waitFor(() => {
      expect(landed.length).toBeGreaterThanOrEqual(sends)
    })
    sched.pauseExecution()
    return landed
  }

  test('a traced run, whose every reduction is sent', async () => {
    const stepper: FiberTraceStepper = {
      render: () => 'a reduction',
      final: () => 'a value',
    }
    const fiber = looping(traceStep)
    const landed = await boundaryAfterEachSend(fiber, makeTask(fiber, true, stepper), 20)
    expect(landed.every((l) => l)).toBe(true)
  })

  test('an untraced run, whose displays are sent', async () => {
    const fiber = trackFiberSteps(
      makeTestFiber(
        Array.from({ length: 20 }, (_, i) =>
          U.mkDisp([U.mkVar('+'), U.mkLit(i), U.mkLit(1), U.mkAp(2)]),
        ),
      ),
    )
    const landed = await boundaryAfterEachSend(fiber, makeTask(fiber), 20)
    expect(landed).toHaveLength(20)
    expect(landed.every((l) => l)).toBe(true)
  })
})

describe('the run a step belongs to (#375)', () => {
  // Untraced, the microtask runs at the end of a burst; traced, every step ends
  // one, so it runs during the await on processStepResult.
  test.for([false, true])('each step sees its own task, and nothing outside a step sees one (traced: %s)', async (traced) => {
    const stepper: FiberTraceStepper = {
      render: () => 'a reduction',
      final: () => 'a value',
    }
    const sched = new Scheduler()
    const seen = new Map<string, Set<string | undefined>>()
    const outsideAStep: (string | undefined)[] = []
    const mkFiber = (name: string) =>
      looping(() => {
        const ids = seen.get(name) ?? new Set()
        ids.add(sched.currentTask()?.id)
        seen.set(name, ids)
        // A callback a library registers runs after the step that made it.
        queueMicrotask(() => {
          outsideAStep.push(sched.currentTask()?.id)
        })
        return traceStep
      })
    const fiberA = mkFiber('a')
    const fiberB = mkFiber('b')
    const a = makeTask(fiberA, traced, stepper)
    const b = makeTask(fiberB, traced, stepper)
    sched.schedule(a)
    sched.schedule(b)
    await waitForSteps(fiberA, 100)
    await waitForSteps(fiberB, 100)
    sched.pauseExecution()
    await sleep(0)
    expect(seen.get('a')).toEqual(new Set([a.id]))
    expect(seen.get('b')).toEqual(new Set([b.id]))
    expect(outsideAStep.length).toBeGreaterThan(0)
    expect(outsideAStep.every((id) => id === undefined)).toBe(true)
  })
})

describe('Stop', () => {
  test('a cancel from a click stops a run of major steps', async () => {
    const sched = new Scheduler()
    const fiber = looping(traceStep)
    const task = makeTask(fiber)
    sched.schedule(task)
    await waitForSteps(fiber, 50)
    // The IDE's Stop button is a click: a macrotask, like this timer.
    const atCancel = await new Promise<number>((resolve) =>
      setTimeout(() => {
        sched.cancelTask(task.id)
        resolve(fiber.stepCallCount)
      }, 0),
    )
    await sleep(50)
    expect(fiber.stepCallCount).toBe(atCancel)
    expect(task.ch.errLog).toEqual([expect.stringContaining('Evaluation cancelled')])
  })
})

describe('an error', () => {
  test('is followed by the await, having already been reported', async () => {
    const sched = new Scheduler()
    const spy = vi.spyOn(sched, 'processStepResult')
    const fiber = looping(() => {
      throw new ScamperError('Runtime', 'boom')
    })
    const done = new Promise<void>((resolve) => {
      sched.schedule({ ...makeTask(fiber), onComplete: resolve })
    })
    await done
    expect(fiber.stepCallCount).toBe(1)
    expect(spy).toHaveBeenCalledTimes(1)
  })
})
