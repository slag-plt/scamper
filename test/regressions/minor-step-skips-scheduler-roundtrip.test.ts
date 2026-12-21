import { describe, expect, test, vi } from 'vitest'
import { Scheduler, SchedulerTask } from '../../src/lpm/scheduler'
import { displayStep, minorStep, StepResult, traceStep } from '../../src/lpm/fiber'
import {
  makeQueryTask,
  makeTask,
  MockFiber,
  patchSchedulerYieldForTests,
  waitForSteps,
} from '../util'

patchSchedulerYieldForTests()

// https://github.com/slag-plt/scamper/issues/730
// https://github.com/slag-plt/scamper/issues/791
//
// `execute` awaited `processStepResult` after *every* step, and a step is a
// single LPM op. For most steps that call has nothing to do: a minor step --
// a `var`, `lit`, `cls`, or scope/handler bookkeeping op -- on any run (#730),
// and a call, `if`, `let` or statement end on a run nobody is tracing (#791).
// The await alone cost ~75ns of a ~300ns step.
//
// The await is NOT removable in general. cancel-task-stale-index (#515) relies
// on it as a *guaranteed* microtask boundary for a cancel deferred out of a
// `send`, and scheduler-task-starvation (#415) pins per-step round-robin
// fairness. Both still hold because every step that can `send` still awaits;
// those two suites are what protects that, and this one pins the other half --
// which steps skip the round-trip, and which do not.

/**
 * Runs one never-ending task whose every step returns `result`, and reports how
 * many times the scheduler took the full round-trip through
 * `processStepResult`.
 */
async function roundTrips(
  result: StepResult,
  mkTask: (fiber: MockFiber) => SchedulerTask,
): Promise<{ steps: number; roundTrips: number }> {
  const sched = new Scheduler()
  const spy = vi.spyOn(sched, 'processStepResult')
  try {
    const fiber = new MockFiber()
    fiber.stepImpl = () => result
    sched.schedule(mkTask(fiber))
    await waitForSteps(fiber, 50)
    sched.pauseExecution()
    return { steps: fiber.stepCallCount, roundTrips: spy.mock.calls.length }
  } finally {
    spy.mockRestore()
  }
}

describe('a step with nothing to process skips the scheduler round-trip', () => {
  test('a minor step does not reach processStepResult (#730)', async () => {
    const { steps, roundTrips: trips } = await roundTrips(minorStep, (f) =>
      makeTask(f),
    )
    expect(steps).toBeGreaterThanOrEqual(50)
    expect(trips).toBe(0)
  })

  test('nor does a major step on a run nobody is tracing (#791)', async () => {
    const { steps, roundTrips: trips } = await roundTrips(traceStep, (f) =>
      makeTask(f),
    )
    expect(steps).toBeGreaterThanOrEqual(50)
    expect(trips).toBe(0)
  })

  test('nor one on a query task, which has no output', async () => {
    const { steps, roundTrips: trips } = await roundTrips(traceStep, (f) =>
      makeQueryTask(f),
    )
    expect(steps).toBeGreaterThanOrEqual(50)
    expect(trips).toBe(0)
  })
})

describe('a step that can send still takes it', () => {
  // The guarantee #515 rests on: anything that might `send` keeps its await.
  test('a major step on a traced run', async () => {
    const { steps, roundTrips: trips } = await roundTrips(traceStep, (f) =>
      makeTask(f, true),
    )
    expect(steps).toBeGreaterThanOrEqual(50)
    expect(trips).toBe(steps)
  })

  test('a display step, traced or not', async () => {
    const { steps, roundTrips: trips } = await roundTrips(displayStep, (f) =>
      makeTask(f),
    )
    expect(steps).toBeGreaterThanOrEqual(50)
    expect(trips).toBe(steps)
  })

  test('every step of a task being single-stepped', async () => {
    // Its gate records the statement index on every step, so the skip must not
    // apply even though the steps are minor.
    const { steps, roundTrips: trips } = await roundTrips(minorStep, (f) => ({
      ...makeTask(f),
      stepping: true,
    }))
    expect(steps).toBeGreaterThanOrEqual(50)
    expect(trips).toBe(steps)
  })

  test('a major step of a task being single-stepped, even untraced', async () => {
    const { steps, roundTrips: trips } = await roundTrips(traceStep, (f) => ({
      ...makeTask(f),
      stepping: true,
    }))
    expect(steps).toBeGreaterThanOrEqual(50)
    expect(trips).toBe(steps)
  })
})
