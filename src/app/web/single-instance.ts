// Two Scamper tabs on one origin share one file system, and both autosave, so
// the second silently clobbers the first. This guard lets only one tab run.
//
// The Web Locks API is the right primitive because the *browser* owns the
// lock's lifetime: it is released when the tab closes or crashes. That is what
// lets this be a plain held lock rather than the timestamped `.scamper.lock`
// file it replaces -- there is no abandoned lock to time out, so no heartbeat,
// no staleness window, and no writes to the file system at all. It also fixes
// two faults of that design: a sleeping machine could make a live lock look
// stale, and the release-on-hidden/re-acquire-on-visible dance left a gap in
// which two tabs could both end up live.
//
// Scope: locks are per-origin per-browser-profile, which is exactly OPFS's
// scope, so this covers precisely the tabs that share storage. It is not for
// files on the server (#357), which settles what several pages do to a file,
// whether they are tabs of one browser or on two computers (#903).

const LOCK_NAME = 'scamper-single-instance'

// Set while the lock is held; calling it resolves the promise keeping the lock
// alive, which is how the Web Locks API is told we are done with it.
let release: (() => void) | null = null

/**
 * Asks for the lock, which is held until {@link releaseLock}, until the tab goes away, or
 * until another tab takes it.
 * @param onLost called if another tab does
 * @returns whether this tab has it now
 */
function request(options: LockOptions, onLost?: () => void): Promise<boolean> {
  return new Promise<boolean>((resolve) => {
    let own: (() => void) | null = null
    navigator.locks.request(LOCK_NAME, options, (lock) => {
      resolve(lock !== null)
      if (lock === null) return
      // The lock is held for as long as this callback's promise is pending, so
      // leave it unsettled until releaseLock() resolves it.
      return new Promise<void>((done) => {
        own = () => {
          release = null
          done()
        }
        release = own
      })
    }).catch(() => {
      // Another tab took it, or this one no longer waits for it.
      resolve(false)
      if (own === null || release !== own) return
      release = null
      onLost?.()
    })
  })
}

/**
 * Acquires the single-instance lock if it is free. Acquiring when already held is a no-op.
 * @param onLost called if another tab takes it later
 * @returns true if this tab may run, false if another live tab holds the lock
 */
export function acquireLock(onLost?: () => void): Promise<boolean> {
  if (release !== null) {
    return Promise.resolve(true)
  }
  // Web Locks needs a secure context. Without it we have no way to detect a
  // second tab, so run anyway: the worst case is the multi-tab hazard that
  // predates any guard, which beats refusing to start the IDE.
  if (!('locks' in navigator)) {
    return Promise.resolve(true)
  }
  return request({ ifAvailable: true }, onLost)
}

/**
 * Waits until the lock is free, as once the tab that holds it is closed, and acquires it.
 * @param signal ends the wait
 * @returns whether this tab has it, rather than having ended the wait
 */
export function waitForLock(signal: AbortSignal, onLost: () => void): Promise<boolean> {
  return request({ signal }, onLost)
}

/** Takes the lock from whichever tab holds it, and from those that wait for it. */
export async function takeLock(onLost: () => void): Promise<void> {
  await request({ steal: true }, onLost)
}

/** Releases the lock, if held. */
export function releaseLock(): void {
  release?.()
}

/** @returns true iff this tab currently holds the lock. */
export function holdsLock(): boolean {
  return release !== null
}
