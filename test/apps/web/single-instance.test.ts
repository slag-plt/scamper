import { afterEach, describe, expect, test } from 'vitest'
import * as SingleInstance from '../../../src/app/web/single-instance'
import { FakeLocks } from '../../stubs/locks'

const LOCK_NAME = 'scamper-single-instance'

describe('single-instance guard', () => {
  afterEach(() => {
    SingleInstance.releaseLock()
    FakeLocks.uninstall()
  })

  test('acquires when no other tab holds the lock', async () => {
    const locks = FakeLocks.install()
    expect(await SingleInstance.acquireLock()).toBe(true)
    expect(SingleInstance.holdsLock()).toBe(true)
    expect(locks.isHeld(LOCK_NAME)).toBe(true)
  })

  test('is refused while another tab holds the lock', async () => {
    const locks = FakeLocks.install()
    locks.hold(LOCK_NAME)
    expect(await SingleInstance.acquireLock()).toBe(false)
    expect(SingleInstance.holdsLock()).toBe(false)
  })

  test('releasing hands the lock to the next acquirer', async () => {
    const locks = FakeLocks.install()
    await SingleInstance.acquireLock()
    SingleInstance.releaseLock()
    // The browser's own bookkeeping frees the name once our callback settles.
    await Promise.resolve()
    expect(SingleInstance.holdsLock()).toBe(false)
    expect(locks.isHeld(LOCK_NAME)).toBe(false)
    expect(await SingleInstance.acquireLock()).toBe(true)
  })

  test('re-acquiring while held is a no-op', async () => {
    FakeLocks.install()
    expect(await SingleInstance.acquireLock()).toBe(true)
    expect(await SingleInstance.acquireLock()).toBe(true)
    // One release is enough, because only one lock was ever taken.
    SingleInstance.releaseLock()
    expect(SingleInstance.holdsLock()).toBe(false)
  })

  test('releasing when nothing is held is harmless', () => {
    FakeLocks.install()
    expect(() => {
      SingleInstance.releaseLock()
    }).not.toThrow()
    expect(SingleInstance.holdsLock()).toBe(false)
  })

  test('a tab that goes away frees the lock without releasing it', async () => {
    const locks = FakeLocks.install()
    await SingleInstance.acquireLock()
    // Standing in for tab death: the browser drops the holder's claim, and the
    // next tab is admitted even though release() never ran. This is the whole
    // reason for using Web Locks over a timestamped file -- no stale lock.
    locks.hold(LOCK_NAME)()
    expect(locks.isHeld(LOCK_NAME)).toBe(false)
  })

  test('runs anyway where Web Locks is unavailable', async () => {
    FakeLocks.uninstall()
    expect('locks' in navigator).toBe(false)
    // Degrading to the pre-existing multi-tab hazard beats refusing to start.
    expect(await SingleInstance.acquireLock()).toBe(true)
  })
})
