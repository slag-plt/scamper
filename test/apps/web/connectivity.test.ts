import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import * as Connectivity from '../../../src/app/web/connectivity'

// The heartbeat that decides whether the IDE is online (#357). What is worth
// pinning is the state machine, not the timing: which answers count as
// reachable, that a failed request is believed immediately, and that recovery
// happens on its own -- because the alternative to all three is the blocking
// error screen this replaced.

const SERVER_URL = 'https://files.example/api/v1'

/** Answers every probe with `ok`, recording the URLs asked for. */
function respondWith(ok: boolean): { calls: string[] } {
  const calls: string[] = []
  vi.stubGlobal('fetch', (url: string) => {
    calls.push(url)
    return Promise.resolve({ ok, status: ok ? 200 : 502 } as Response)
  })
  return { calls }
}

/** Rejects every probe, as `fetch` does when nothing answers. */
function respondUnreachable(): void {
  vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
}

beforeEach(() => {
  vi.useFakeTimers()
})

afterEach(() => {
  Connectivity.stop()
  vi.useRealTimers()
  vi.unstubAllGlobals()
})

describe('probing', () => {
  test('a healthy server is online', async () => {
    const { calls } = respondWith(true)
    Connectivity.start(SERVER_URL)

    expect(await Connectivity.checkNow()).toBe('online')
    expect(calls[0]).toBe(`${SERVER_URL}/health`)
  })

  test('an unreachable server is offline', async () => {
    respondUnreachable()
    Connectivity.start(SERVER_URL)

    expect(await Connectivity.checkNow()).toBe('offline')
    expect(Connectivity.connection.value).toBe('offline')
  })

  // A proxy that is up while the server behind it is down answers, but not with
  // anything usable -- so a reply is not on its own evidence of being online.
  test('a 502 from the proxy in front of the server is offline', async () => {
    respondWith(false)
    Connectivity.start(SERVER_URL)

    expect(await Connectivity.checkNow()).toBe('offline')
  })

  test('a deployment with no server is always online', async () => {
    respondUnreachable()

    // No start(): this is `npm run dev`, where there is nothing to be out of
    // reach of and nothing should ever be blocked.
    expect(await Connectivity.checkNow()).toBe('online')
    expect(Connectivity.connection.value).toBe('online')
  })
})

describe('reacting to real requests', () => {
  test('a failed request is believed without waiting for a heartbeat', () => {
    respondWith(true)
    Connectivity.start(SERVER_URL)

    Connectivity.reportUnreachable()

    expect(Connectivity.connection.value).toBe('offline')
  })

  test('listeners hear each change once, not each beat', async () => {
    respondUnreachable()
    Connectivity.start(SERVER_URL)
    const seen: string[] = []
    const unsubscribe = Connectivity.onConnectionChange((state) => {
      seen.push(state)
    })

    await Connectivity.checkNow()
    await Connectivity.checkNow()
    expect(seen).toEqual(['offline'])

    respondWith(true)
    await Connectivity.checkNow()
    await Connectivity.checkNow()
    expect(seen).toEqual(['offline', 'online'])

    unsubscribe()
  })
})

describe('recovering', () => {
  test('the heartbeat comes back online by itself', async () => {
    respondUnreachable()
    Connectivity.start(SERVER_URL)
    await vi.advanceTimersByTimeAsync(0)
    expect(Connectivity.connection.value).toBe('offline')

    // The server comes back. Nobody clicks anything; the next beat notices.
    respondWith(true)
    await vi.advanceTimersByTimeAsync(6_000)

    expect(Connectivity.connection.value).toBe('online')
  })

  // A probe already awaiting `fetch` when `stop()` runs would otherwise record
  // its answer afterwards, putting a torn-down module back into a state nothing
  // is watching or clearing.
  test('a probe in flight when stopped cannot revive the state', async () => {
    let answer: (value: unknown) => void = () => undefined
    vi.stubGlobal(
      'fetch',
      () =>
        new Promise((resolve) => {
          answer = resolve
        }),
    )
    Connectivity.start(SERVER_URL)
    const probe = Connectivity.checkNow()

    Connectivity.stop()
    // The server's reply lands after teardown, and is discarded.
    answer({ ok: false, status: 502 })
    await probe

    expect(Connectivity.connection.value).toBe('online')
  })

  test('stopping leaves nothing running', async () => {
    const { calls } = respondWith(true)
    Connectivity.start(SERVER_URL)
    await vi.advanceTimersByTimeAsync(0)
    const asked = calls.length

    Connectivity.stop()
    await vi.advanceTimersByTimeAsync(120_000)

    expect(calls.length).toBe(asked)
  })
})

describe('the notice for everyone (#920)', () => {
  const DOWN = { text: 'Down on Friday', at: '2026-12-27T14:00:00.000Z', endsAt: null }

  /** Answers every probe with `body`, as the server does. */
  const say = (body: object | string, status = 200) => {
    vi.stubGlobal('fetch', () => Promise.resolve(
      typeof body === 'string' ? new Response(body) : Response.json(body, { status })))
  }

  beforeEach(async () => {
    say({ status: 'ok', notice: DOWN })
    Connectivity.start(SERVER_URL)
    await Connectivity.checkNow()
  })

  test('comes with the heartbeat, and goes with it', async () => {
    expect(Connectivity.notice.value).toEqual(DOWN)
    say({ status: 'ok' })
    await vi.advanceTimersByTimeAsync(21_000)
    expect(Connectivity.notice.value).toBeNull()
    say({ status: 'ok', notice: { ...DOWN, text: 'Up again' } })
    await vi.advanceTimersByTimeAsync(21_000)
    expect(Connectivity.notice.value?.text).toBe('Up again')
  })

  test.each([
    ['does not answer', () => { respondUnreachable() }],
    ['has no database', () => { say({ status: 'degraded' }, 503) }],
    ['is behind a page that asks one to sign in', () => { say('<!DOCTYPE html>') }],
  ])('stays while the server %s', async (_, change) => {
    change()
    await Connectivity.checkNow()
    expect(Connectivity.notice.value).toEqual(DOWN)
  })

  test('is not there any more once nobody asks', () => {
    Connectivity.stop()
    expect(Connectivity.notice.value).toBeNull()
  })
})
