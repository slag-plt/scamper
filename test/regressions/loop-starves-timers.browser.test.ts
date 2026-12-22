// Regression (#802): a program that never finishes froze the page. The
// scheduler yielded with the browser's `scheduler.yield()`, whose continuations
// Chromium runs ahead of timers, so no `setTimeout` fired while a program was
// looping -- the live-evaluation watchdog and the `@example` limit among them.
//
// Only a real browser shows this: jsdom and Node have no `scheduler.yield()`,
// so they always yielded the other way (see test/vitest.browser.config.ts).
import { beforeAll, expect, test } from 'vitest'
import Scamper, { initialize } from '../../src/scamper'
import { SimpleErrorChannel } from '../../src/lpm/output/simple-error'
import { DiscardOutput } from '../../src/lpm/output/discard'

beforeAll(async () => {
  await initialize()
})

test('a timer fires while a program loops, and can stop it', async () => {
  const scamper = Scamper.getInstance()
  const run = await scamper.execute({
    src: '(define spin (lambda (n) (spin n)))\n(spin 1)',
    out: new DiscardOutput(),
    err: new SimpleErrorChannel(),
  })
  if (run === null) throw new Error('the program did not compile')

  // Frames keep coming even when timers starve, so they are what bounds the
  // wait: a failure is reported here rather than as a hung browser.
  const firedFirst = await new Promise<'timer' | 'frames'>((resolve) => {
    setTimeout(() => {
      resolve('timer')
    }, 50)
    let frames = 0
    const countFrame = () => {
      frames++
      if (frames >= 120) resolve('frames')
      else requestAnimationFrame(countFrame)
    }
    requestAnimationFrame(countFrame)
  })
  scamper.cancel(run.id)

  expect(firedFirst).toBe('timer')
})
