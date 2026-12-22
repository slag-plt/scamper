/**
 * Yields control back to the event loop between scheduler execution rounds, by
 * way of a MessageChannel macrotask. Unlike setTimeout, MessageChannel isn't
 * subject to the 4ms-nesting/background-tab throttling clamps, which is why
 * schedulers like React's use it too.
 *
 * Not the browser's own `scheduler.yield()`, though it is made for this:
 * Chromium resumes its continuations ahead of timers, so a program that never
 * finishes starves every `setTimeout` on the page -- including the time limits
 * that exist to stop such a program (#802). A MessageChannel costs a
 * compute-bound program about 2% more.
 */
export function schedulerYield(): Promise<void> {
  return new Promise((resolve) => {
    const channel = new MessageChannel()
    channel.port1.onmessage = () => {
      // N.B., in Node, an open MessagePort counts as an active handle and
      // keeps the event loop (and thus the process) alive indefinitely, so
      // close both ends once the round trip completes.
      channel.port1.close()
      channel.port2.close()
      resolve()
    }
    channel.port2.postMessage(undefined)
  })
}
