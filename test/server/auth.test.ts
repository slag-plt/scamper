// @vitest-environment node

import { inspect } from 'node:util'
import { beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'
import { accountOf, createAccount, resetPassword } from '../../server/src/accounts'
import { authHandlerOf } from '../../server/src/auth'
import type { Log } from '../../server/src/event-log'
import { memoryAuth, ORIGIN } from './memory-auth'

const cookiesIn = (headers: Headers) =>
  headers.getSetCookie().map((each) => each.split(';')[0]).join('; ')

/** Signs in to an account that is new. @returns what that browser can ask from then on */
async function signIn(auth: ReturnType<typeof memoryAuth>['auth']) {
  const { email, password } = await createAccount(auth, 'ada@example.edu', 'Ada')
  const { headers } = await auth.api.signInEmail({ body: { email, password }, returnHeaders: true })
  const cookie = cookiesIn(headers)
  const ask = (path: string, init?: RequestInit) =>
    auth.handler(new Request(`${ORIGIN}/api/auth/${path}`, {
      ...init,
      headers: { 'content-type': 'application/json', origin: ORIGIN, cookie },
    }))
  return Object.assign(ask, { cookie })
}

describe('one\'s own name (#920)', () => {
  const { tables, auth } = memoryAuth()
  let ask: Awaited<ReturnType<typeof signIn>>

  beforeAll(async () => { ask = await signIn(auth) })

  const change = (body: object) =>
    ask('update-user', { method: 'POST', body: JSON.stringify(body) })

  const PICTURE = 'https://example.edu/ada.png'
  const LENGTH = 'A name has to be 1 to 100 characters long.'
const HIDDEN = 'A name cannot have line breaks or hidden characters in it.'
  const ONLY = 'You can only change your name.'

  test('changes without the spaces around it, and the session stays', async () => {
    const response = await change({ name: ' Ada Lovelace  ' })
    expect(response.status).toBe(200)
    // The live connections of this browser's tabs go by its cookie.
    expect(cookiesIn(response.headers)).toBe(ask.cookie)
    expect(await (await ask('get-session')).json())
      .toMatchObject({ user: { name: 'Ada Lovelace', email: 'ada@example.edu' } })
  })

  test.each([
    ['100 characters', 'x'.repeat(100)],
    ['other letters', 'محمد'],
    ['a joiner between them', 'علی\u200cرضا'],
    ['an emoji of several characters', 'Ada 👩🏽\u200d💻'],
  ])('can have %s', async (_, name) => {
    expect((await change({ name: ` ${name} ` })).status).toBe(200)
    expect(tables.user[0].name).toBe(name)
  })

  test.each([
    ['an empty one', { name: '' }, LENGTH],
    ['one of spaces', { name: ' \n ' }, LENGTH],
    ['a longer one', { name: 'x'.repeat(101) }, LENGTH],
    ['one with a line of its own', { name: 'Ben\nadmin: yes' }, HIDDEN],
    ['one with a cell of its own', { name: 'Ben\troot@example.edu' }, HIDDEN],
    ['one that talks to a terminal', { name: 'Ben\u001b[1A' }, HIDDEN],
    ['one that turns what is after it', { name: '\u202eneB' }, HIDDEN],
    ['one that nobody can see', { name: '\u200b\u3164' }, HIDDEN],
    ['what is no text', { name: 7 }, ONLY],
    ['nothing', {}, ONLY],
    ['a picture', { image: PICTURE }, ONLY],
    ['a picture beside it', { name: 'Grace', image: PICTURE }, ONLY],
    ['an address beside it', { name: 'Grace', email: 'grace@example.edu' }, ONLY],
    ['another field beside it', { name: 'Grace', emailVerified: false }, ONLY],
  ])('does not change to %s', async (_, body, message) => {
    const before = { ...tables.user[0] }
    const response = await change(body)
    expect([response.status, await response.json()])
      .toEqual([400, expect.objectContaining({ message })])
    expect(tables.user[0]).toEqual(before)
  })

  test('is nobody else\'s to change', async () => {
    const before = { ...tables.user[0] }
    const { status } = await auth.handler(new Request(`${ORIGIN}/api/auth/update-user`, {
      method: 'POST',
      headers: { 'content-type': 'application/json', origin: ORIGIN },
      body: JSON.stringify({ name: 'Grace' }),
    }))
    expect(status).toBe(401)
    expect(tables.user[0]).toEqual(before)
  })
})

test('a sign-in is noted, also if it fails, but no other request', async () => {
  const note = vi.fn(() => Promise.resolve())
  const { auth, tables } = memoryAuth({ note })
  const ask = await signIn(auth)
  await ask('get-session')
  const { status } = await ask('sign-in/email', {
    method: 'POST',
    body: JSON.stringify({ email: 'ada@example.edu', password: 'wrong' }),
  })
  expect(status).toBe(401)
  const { id } = tables.user[0]
  await vi.waitFor(() => {
    expect(note.mock.calls).toEqual([
      [{ kind: 'signed-in', actorId: id }],
      [{ kind: 'sign-in-failed', actorId: null, subjectId: id, detail: '1' }],
    ])
  })
})

describe('guessing a password (#990)', () => {
  const RIGHT = 'the right one'
  const WAIT = 'Too many wrong passwords. Try again in a second.'

  let auth: ReturnType<typeof memoryAuth>['auth']
  const note = vi.fn<Log['note']>()

  beforeEach(async () => {
    note.mockReset().mockResolvedValue()
    ;({ auth } = memoryAuth({ note }))
    await createAccount(auth, 'ada@example.edu', 'Ada', RIGHT)
    await createAccount(auth, 'ben@example.edu', 'Ben', RIGHT)
  })

  const post = async (path: string, body: object, headers: Record<string, string> = {}) => {
    const response = await auth.handler(new Request(`${ORIGIN}/api/auth/${path}`, {
      method: 'POST',
      headers: { 'content-type': 'application/json', origin: ORIGIN, ...headers },
      body: JSON.stringify(body),
    }))
    const { message } = await response.clone().json() as { message?: string }
    return { status: response.status, message, cookie: cookiesIn(response.headers) }
  }

  const signIn = async (password: string, who = 'ada', from = '203.0.113.1') => {
    const { status, message } = await post('sign-in/email',
      { email: `${who}@example.edu`, password }, { 'x-forwarded-for': from })
    return [status, message]
  }

  const guess = (count: number, who?: string) =>
    Promise.all(Array.from({ length: count }, () => signIn('a guess', who)))

  const INVALID = [401, 'Invalid email or password']

  test('has to wait after ten, also with the right one', async () => {
    expect(await guess(10)).toEqual(Array(10).fill(INVALID))
    expect(await signIn('a guess')).toEqual([429, WAIT])
    expect(await signIn(RIGHT)).toEqual([429, WAIT])
    // With other capitals it is the same account.
    expect(await signIn(RIGHT, 'ADA')).toEqual([429, WAIT])
    await new Promise((resolve) => { setTimeout(resolve, 1000) })
    expect(await signIn(RIGHT)).toEqual([200, undefined])
    expect(await signIn('a guess')).toEqual(INVALID)
  })

  test('is in the way of nobody at another address, or with another account', async () => {
    await guess(10)
    expect(await signIn(RIGHT, 'ada', '203.0.113.2')).toEqual([200, undefined])
    expect(await signIn(RIGHT, 'ben')).toEqual([200, undefined])
  })

  // A website that someone visits can ask for anything with their address.
  test.each(['https://elsewhere.example.com', 'null'])(
    'is no try if a page of another site asks for it: %s', async (origin) => {
      const body = { email: 'ada@example.edu', password: 'a guess' }
      // BetterAuth also counts what one address asks for, in all of these tests together.
      const from = '203.0.113.3'
      for (let i = 0; i < 12; i++) {
        expect(await post('sign-in/email', body, { origin, 'x-forwarded-for': from }))
          .toMatchObject({ status: 403, message: 'Invalid origin' })
      }
      expect(await signIn(RIGHT, 'ada', from)).toEqual([200, undefined])
      expect(note).toHaveBeenCalledOnce()
    })

  test('has to wait as well after many at once', async () => {
    const answers = (await guess(30)).map(([status]) => status)
    expect(answers.filter((status) => status === 401)).toHaveLength(10)
    expect(answers.filter((status) => status === 429)).toHaveLength(20)
  })

  test('does not tell whether there is such an account', async () => {
    expect(await guess(10, 'nobody')).toEqual(Array(10).fill(INVALID))
    expect(await signIn('a guess', 'nobody')).toEqual([429, WAIT])
    expect(note).not.toHaveBeenCalled()
  })

  test('is noted the first time and the tenth', async () => {
    await guess(10)
    await vi.waitFor(() => { expect(note).toHaveBeenCalledTimes(2) })
    expect(note.mock.calls.map(([{ kind, detail }]) => [kind, detail]))
      .toEqual([['sign-in-failed', '1'], ['sign-in-failed', '10']])
  })

  test('goes on if that cannot be noted', async () => {
    const { internalAdapter } = await auth.$context
    const logged = vi.spyOn(console, 'error').mockReturnValue()
    const find = internalAdapter.findUserByEmail.bind(internalAdapter)
    vi.spyOn(internalAdapter, 'findUserByEmail')
      .mockImplementationOnce(find).mockRejectedValueOnce(new Error('No connection'))
    expect(await signIn('a guess')).toEqual(INVALID)
    await vi.waitFor(() => { expect(logged).toHaveBeenCalledOnce() })
    expect(await signIn(RIGHT)).toEqual([200, undefined])
  })

  test('has to wait as well on a page that someone finds open', async () => {
    const { cookie } = await post('sign-in/email', { email: 'ada@example.edu', password: RIGHT })
    const change = async (currentPassword: string) => (await post(
      'change-password', { currentPassword, newPassword: 'a new password' }, { cookie })).status
    for (let i = 0; i < 10; i++) expect(await change('a guess')).toBe(400)
    expect(await change(RIGHT)).toBe(429)
    // Which is in the way of nobody who signs in.
    expect(await signIn(RIGHT)).toEqual([200, undefined])
  })
})

// Which another site of the same domain cannot set (#995).
test.each([
  ['https://scamper.example.edu', /^__Host-better-auth\.session_token=.*; Path=\/;.* Secure/],
  ['http://localhost:8080', /^better-auth\.session_token=/],
])('at %s the session is in a cookie of its own', async (origin, expected) => {
  const { auth } = memoryAuth(undefined, origin)
  const { email, password } = await createAccount(auth, 'ada@example.edu', 'Ada')
  const { headers } = await auth.api.signInEmail({ body: { email, password }, returnHeaders: true })
  const [cookie, ...others] = headers.getSetCookie()
  expect(cookie).toMatch(expected)
  expect(cookie).not.toMatch(/Domain/i)
  expect(others).toEqual([])
  const session = await auth.api.getSession({ headers: new Headers({ cookie: cookiesIn(headers) }) })
  expect(session?.user.email).toBe(email)
})

// BetterAuth would let three through (#920).
test('a class at one address can change their passwords together, and guessing is limited', async () => {
  const { auth } = memoryAuth()
  const change = async (address: string) => {
    const { status } = await auth.handler(new Request(`${ORIGIN}/api/auth/change-password`, {
      method: 'POST',
      headers: { 'content-type': 'application/json', origin: ORIGIN, 'x-forwarded-for': address },
      body: JSON.stringify({ currentPassword: 'a guess', newPassword: 'a new password' }),
    }))
    return status
  }
  // Without a session, so that nothing is hashed and this is quick.
  const tries = await Promise.all(Array.from({ length: 30 }, () => change('203.0.113.1')))
  expect(tries).toEqual(Array(30).fill(401))
  expect(await change('203.0.113.1')).toBe(429)
  expect(await change('203.0.113.2')).toBe(401)
})

describe('a new password (#920)', () => {
  const OLD = 'the old password'
  const NEW = 'the new password'

  let auth: ReturnType<typeof memoryAuth>['auth']
  const note = vi.fn<Log['note']>()
  /** The cookies of three browsers, of which the last is someone else's. */
  let here: string
  let there: string
  let other: string

  const signIn = async (email: string) => {
    const { headers } =
      await auth.api.signInEmail({ body: { email, password: OLD }, returnHeaders: true })
    return cookiesIn(headers)
  }
  const change = (currentPassword: string) =>
    auth.handler(new Request(`${ORIGIN}/api/auth/change-password`, {
      method: 'POST',
      headers: { 'content-type': 'application/json', origin: ORIGIN, cookie: here },
      body: JSON.stringify({ currentPassword, newPassword: NEW }),
    }))
  /** @returns which of the three are signed in */
  const signedIn = () => Promise.all([here, there, other].map(async (cookie) =>
    await auth.api.getSession({ headers: new Headers({ cookie }) }) !== null))

  beforeEach(async () => {
    note.mockResolvedValue()
    ;({ auth } = memoryAuth({ note }))
    await createAccount(auth, 'ada@example.edu', 'Ada', OLD)
    await createAccount(auth, 'ben@example.edu', 'Ben', OLD)
    here = await signIn('ada@example.edu')
    there = await signIn('ada@example.edu')
    other = await signIn('ben@example.edu')
  })

  test('ends the other sessions, and leaves this one with its cookie', async () => {
    const { status, headers } = await change(OLD)
    expect([status, headers.getSetCookie()]).toEqual([200, []])
    expect(await signedIn()).toEqual([true, false, true])
  })

  test('does so without waiting for the log', async () => {
    let atThatMoment: boolean[] = []
    note.mockImplementationOnce(async () => { atThatMoment = await signedIn() })
    await change(OLD)
    expect(atThatMoment).toEqual([true, false, true])
  })

  test('ends none if the present one is wrong', async () => {
    expect((await change('a guess')).status).toBe(400)
    expect(await signedIn()).toEqual([true, true, true])
  })

  test('is no success if the others go on', async () => {
    const { adapter } = await auth.$context
    vi.spyOn(adapter, 'deleteMany').mockRejectedValueOnce(new Error('No connection'))
    expect((await change(OLD)).status).toBe(500)
    expect(await signedIn()).toEqual([true, true, true])
    // The password has changed by then.
    expect((await change(OLD)).status).toBe(400)
  })

  // BetterAuth compares the present one, and then takes a while for the new one (#999).
  test('does not take the place of one that it was reset to meanwhile', async () => {
    const { password } = await auth.$context
    const { hash } = password
    const RESET = 'from the administrator'
    note.mockClear()
    vi.spyOn(password, 'hash').mockImplementationOnce(async (typed) => {
      await resetPassword(auth, await accountOf(auth, 'ada@example.edu'), RESET)
      return hash(typed)
    })
    expect((await change(OLD)).status).toBe(400)
    expect(note).not.toHaveBeenCalledWith(expect.objectContaining({ kind: 'own-password-changed' }))
    const signInWith = (typed: string) => auth.api
      .signInEmail({ body: { email: 'ada@example.edu', password: typed } })
      .then(() => true, () => false)
    expect([await signInWith(NEW), await signInWith(OLD), await signInWith(RESET)])
      .toEqual([false, false, true])
  })

  test('does not do so either if it is reset just before it is written', async () => {
    const { password } = await auth.$context
    const { verify } = password
    const id = await accountOf(auth, 'ada@example.edu')
    let start: () => void = () => undefined
    // Not from within the request, or BetterAuth would take it for a part of that.
    const reset = new Promise<void>((resolve) => { start = resolve })
      .then(() => resetPassword(auth, id, 'from the administrator'))
    vi.spyOn(password, 'verify').mockImplementationOnce(verify).mockImplementationOnce(async (typed) => {
      const isRight = await verify(typed)
      start()
      await reset
      return isRight
    })
    expect((await change(OLD)).status).toBe(400)
    const signInWith = (typed: string) => auth.api
      .signInEmail({ body: { email: 'ada@example.edu', password: typed } })
      .then(() => true, () => false)
    expect([await signInWith(NEW), await signInWith('from the administrator')])
      .toEqual([false, true])
  })

  test('is not in what is logged if it cannot be written', async () => {
    const { adapter } = await auth.$context
    const logged = vi.spyOn(console, 'error').mockReturnValue()
    vi.spyOn(adapter, 'updateMany').mockRejectedValueOnce(
      Object.assign(new Error('No connection'), { sql: 'UPDATE account SET password = "the hash"' }))
    expect((await change(OLD)).status).toBe(500)
    expect(inspect(logged.mock.calls, { depth: 10 })).not.toContain('the hash')
    expect(logged).toHaveBeenCalled()
  })

  test('is the one to sign in with from then on', async () => {
    expect((await change(OLD)).status).toBe(200)
    const signInWith = (typed: string) => auth.api
      .signInEmail({ body: { email: 'ada@example.edu', password: typed } })
      .then(() => true, () => false)
    expect([await signInWith(OLD), await signInWith(NEW)]).toEqual([false, true])
  })

  test.each([
    ['resets it', async () => {
      await resetPassword(auth, await accountOf(auth, 'ada@example.edu'), NEW)
    }],
    ['changes it', async () => { expect((await change(OLD)).status).toBe(200) }],
  ])('also lets nobody in who began to sign in before someone %s', async (_, act) => {
    const { password } = await auth.$context
    const { verify } = password
    vi.spyOn(password, 'verify').mockImplementationOnce(async (typed) => {
      const isRight = await verify(typed)
      await act()
      return isRight
    })
    note.mockClear()
    const { status, headers } = await auth.handler(new Request(`${ORIGIN}/api/auth/sign-in/email`, {
      method: 'POST',
      headers: { 'content-type': 'application/json', origin: ORIGIN },
      body: JSON.stringify({ email: 'ada@example.edu', password: OLD }),
    }))
    expect(status).toBe(401)
    expect(note).not.toHaveBeenCalledWith(expect.objectContaining({ kind: 'signed-in' }))
    expect(await auth.api.getSession({ headers: new Headers({ cookie: cookiesIn(headers) }) }))
      .toBeNull()
  })
})

describe('what BetterAuth gets to see', () => {
  const { auth } = memoryAuth()
  const handler = vi.fn(auth.handler)
  const answer = authHandlerOf({ handler })
  const post = (path: string, body: BodyInit, headers = {}) =>
    answer(new Request(`${ORIGIN}/api/auth${path}`, {
      method: 'POST',
      headers: { 'content-type': 'application/json', origin: ORIGIN, ...headers },
      body,
      duplex: 'half',
    } as RequestInit))

  beforeEach(() => { handler.mockClear() })

  test('is a sign-in, a look at the session and a sign-out', async () => {
    const { email, password } = await createAccount(auth, 'grace@example.edu', 'Grace')
    const signedIn = await post('/sign-in/email', JSON.stringify({ email, password }))
    expect(signedIn.status).toBe(200)
    const cookie = cookiesIn(signedIn.headers)
    const session = () => answer(new Request(`${ORIGIN}/api/auth/get-session`, { headers: { cookie } }))
    expect(await (await session()).json()).toMatchObject({ user: { name: 'Grace' } })
    expect((await post('/sign-out', '{}', { cookie })).status).toBe(200)
    expect(await (await session()).json()).toBeNull()
  })

  // The last is as the front end asks, which has no body for this.
  test('is a body as it was sent, or none', async () => {
    handler.mockImplementation((request) => request.text().then((text) => new Response(text)))
    expect(await (await post('/sign-in/email', '{"email":"é"}')).text()).toBe('{"email":"é"}')
    expect(await (await post('/sign-out', '')).text()).toBe('')
    expect(handler.mock.lastCall?.[0].body).toBeNull()
    handler.mockImplementation(auth.handler)
  })

  // Whether it says how long it is or not.
  test('is nothing that is far too long (#977)', async () => {
    const long = 'x'.repeat(100_000)
    const chunked = new ReadableStream({
      start(controller) {
        for (let i = 0; i < 10; i++) controller.enqueue(new TextEncoder().encode(long))
        controller.close()
      },
    })
    for (const body of [JSON.stringify({ email: long }), chunked]) {
      expect((await post('/sign-in/email', body)).status).toBe(413)
    }
    expect(handler).not.toHaveBeenCalled()
  })

  test.each([
    '/sign-up/email', '/reset-password', '/sign-in/social', '/verify-email', '/ok', '/list-sessions',
    '', '/', '/sign-in/email/', '//sign-in/email', `/${'/'.repeat(10_000)}x`,
  ])('is no other route, such as %.20s (#991)', async (path) => {
    expect((await post(path, '{}')).status).toBe(404)
    expect(handler).not.toHaveBeenCalled()
  })
})
