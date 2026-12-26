import { describe, expect, test, vi } from 'vitest'
import { sessionUser } from '../../server/src/session-user'
import type { Auth } from '../../server/src/auth'

// Who a request belongs to, and -- the part worth pinning -- what happens when
// that cannot be determined at all.
//
// BetterAuth reads a session with a database query and converts every failure
// of it into a thrown error, so an unreachable database arrives as an exception
// rather than as an absent session. Letting it propagate answers 500, which the
// IDE shows as an error over the editor; the route layer instead wants a null
// it can turn into 503 by asking whether the store is reachable.

const ADA = { id: 'user-1', name: 'Ada' }

/** An `auth` whose session lookup does whatever the test needs. */
function authWith(getSession: () => Promise<unknown>): Auth {
  return { api: { getSession } } as unknown as Auth
}

describe('sessionUser', () => {
  test('a signed-in request is its user', async () => {
    const auth = authWith(() => Promise.resolve({ user: ADA }))

    expect(await sessionUser(auth, {})).toEqual(ADA)
  })

  test('no session is null', async () => {
    const auth = authWith(() => Promise.resolve(null))

    expect(await sessionUser(auth, {})).toBeNull()
  })

  // Someone else has signed in since, in another tab of the same browser.
  test('a page that shows someone else\'s files has no session', async () => {
    const auth = authWith(() => Promise.resolve({ user: ADA }))

    expect(await sessionUser(auth, { 'scamper-account': 'user-1' })).toEqual(ADA)
    expect(await sessionUser(auth, { 'scamper-account': 'user-2' })).toBeNull()
  })

  // The regression this module exists for. Before, the throw propagated and the
  // request answered 500 -- so a database outage put an undismissable error
  // over a student's editor instead of the offline state built for it.
  test('a session that cannot be read is null, not a thrown 500', async () => {
    const auth = authWith(() =>
      Promise.reject(new Error('Failed to get session')),
    )

    await expect(sessionUser(auth, {})).resolves.toBeNull()
  })

  // Swallowing it silently would hide a genuine bug in the same shape as an
  // outage, so the caller is told either way and logs it.
  test('the failure is reported rather than swallowed', async () => {
    const failure = new Error('Failed to get session')
    const auth = authWith(() => Promise.reject(failure))
    const onError = vi.fn()

    await sessionUser(auth, {}, onError)

    expect(onError).toHaveBeenCalledWith(failure)
  })

  test('a successful read reports nothing', async () => {
    const auth = authWith(() => Promise.resolve({ user: ADA }))
    const onError = vi.fn()

    await sessionUser(auth, {}, onError)

    expect(onError).not.toHaveBeenCalled()
  })
})
