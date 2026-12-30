import { Worker } from 'node:worker_threads'

/** How many times in a row the server may be found stuck. */
const MAX_MISSED = 10

// Plain JavaScript, since a thread of its own cannot load TypeScript everywhere. It counts
// what it misses rather than the time, or a computer that was asleep would seem stuck.
const WATCH = `
  const { workerData: { beats, everyMs } } = require('node:worker_threads')
  let last = -1
  let missed = 0
  setInterval(() => {
    const now = Atomics.load(beats, 0)
    missed = now === last ? missed + 1 : 0
    last = now
    if (missed < ${MAX_MISSED}) return
    require('node:fs').writeSync(2, 'The server is stuck, and ends.\\n')
    process.kill(process.pid, 'SIGKILL')
  }, everyMs)
`

/**
 * Ends this process once it is stuck, which it cannot do itself then. Docker starts it
 * again, and pages still have what was not stored.
 * @param afterMs about how long it has to be stuck
 */
export function endIfStuck(afterMs = 30_000): void {
  const everyMs = afterMs / MAX_MISSED
  const beats = new Int32Array(new SharedArrayBuffer(4))
  setInterval(() => { Atomics.add(beats, 0, 1) }, everyMs).unref()
  // Without the loader for TypeScript that this process may have been started with.
  new Worker(WATCH, { eval: true, execArgv: [], workerData: { beats, everyMs } }).unref()
}
