// What the server answers, whatever browser asks, so that this needs none.

import { describe, expect, test } from 'vitest'

import {
  addressOf,
  ADMIN_URL,
  ADMINISTRATOR,
  ask,
  askDatabase,
  filesUrl,
  fileUrl,
  personWithoutPage,
  putFile,
  save,
  SCAMPER_URL,
  script,
  signInWith,
  storedIn,
  student,
} from './server'

const STUDENT = student(1)

/** Does something `count` times at once. @returns the different results */
const atOnce = async <T>(count: number, work: (i: number) => Promise<T>): Promise<T[]> =>
  [...new Set(await Promise.all(Array.from({ length: count }, (_, i) => work(i))))]

// Some of them take a while, and none is in the way of another.
describe.concurrent('the server', () => {
  // As behind a campus network (#861). It should see the address that the proxies pass on,
  // and not their own.
  test('lets a whole class sign in at once, from one address', async () => {
    const address = '203.0.113.9'
    const sessions = async () =>
      Number(await askDatabase(`SELECT COUNT(*) FROM session WHERE ipAddress = '${address}'`))
    const before = await sessions()
    const { request } = await personWithoutPage()
    const names = Array.from({ length: 30 }, (_, i) => `user${1 + i % 16}`)
    expect(await atOnce(30, (i) => signInWith(request, names[i], names[i], address))).toEqual([200])
    expect(await sessions()).toBe(before + 30)
  })

  test('shows accounts, the log and the database to an administrator only', async () => {
    const someone = await personWithoutPage(STUDENT)
    const administrator = await personWithoutPage(ADMINISTRATOR)
    const statuses = async ({ request }: typeof someone, password: string) => [
      (await request.get(`${ADMIN_URL}/accounts`)).status(),
      (await request.get(`${ADMIN_URL}/log`)).status(),
      (await request.post(`${ADMIN_URL}/database/copy`, {
        headers: { origin: SCAMPER_URL }, data: { password },
      })).status(),
    ]
    expect(await statuses(someone, STUDENT)).toEqual([403, 403, 403])
    // The last with a wrong password.
    expect(await statuses(administrator, STUDENT)).toEqual([200, 200, 400])

    const { accounts } = await ask<{ accounts: { email: string; activeAt: string | null }[] }>(
      administrator, 'GET', `${ADMIN_URL}/accounts`)
    // They have just signed in.
    expect(accounts.find(({ email }) => email === addressOf(STUDENT))?.activeAt).toMatch(/^20/)
    const page = await administrator.request.get(`${SCAMPER_URL}/admin`)
    expect(await page.text()).toContain('<title>Administration')
  })

  test('keeps a file, and takes no save that expects something else in it (#884)', async () => {
    const someone = await personWithoutPage(STUDENT)
    await putFile(someone, 'kept.scm', '(+ 1 2)\n')
    const url = await fileUrl(someone, 'kept.scm')
    expect(await save(someone, url, 'other', { 'If-Match': '"not-what-it-holds"' })).toBe(412)
    expect(await storedIn(someone, 'kept.scm')).toBe('(+ 1 2)\n')
    const { files } = await ask<{ files: { name: string }[] }>(
      someone, 'GET', await filesUrl(someone))
    expect(files.map(({ name }) => name)).toContain('kept.scm')
  })

  test('takes many new files at once, as when a class starts a lab (#901)', async () => {
    const someone = await personWithoutPage(STUDENT)
    const files = await filesUrl(someone)
    expect(await atOnce(30, (i) =>
      save(someone, `${files}/new-${i}.scm`, 'new', { 'If-Match': '"nothing-yet"' }))).toEqual([204])
  })

  // And not by hanging up on the proxy, which would answer 502. That happened to some and
  // not to others (#889).
  test('refuses a file over the limit', async () => {
    const someone = await personWithoutPage(STUDENT)
    const large = Buffer.alloc(12_000_000)
    const url = await fileUrl(someone, 'large.png')
    for (let i = 0; i < 10; i++) {
      expect(await save(someone, url, large)).toBe(413)
    }
  })

  // Also not by hanging up. The proxy refuses the large sign-in, before the server has to.
  test('keeps nothing large of what someone without a session sends (#977)', async () => {
    const stranger = await personWithoutPage()
    const url = await fileUrl(await personWithoutPage(STUDENT), 'large.png')
    const large = Buffer.alloc(12_000_000)
    const statusOf = async (path: string, data: string | Buffer) =>
      (await stranger.request.post(`${SCAMPER_URL}/api/auth/${path}`, {
        data, headers: { origin: SCAMPER_URL, 'content-type': 'application/json' },
      })).status()
    for (let i = 0; i < 10; i++) {
      expect(await save(stranger, url, large)).toBe(401)
      expect(await statusOf('sign-in/email', large.subarray(0, 100_000))).toBe(413)
    }
    // Which it does read, and finds no address in.
    expect(await statusOf('sign-in/email', '{}')).toBe(400)
    expect(await statusOf('sign-up/email', '{}')).toBe(404)
  })

  test('has files for nobody without a session, or with that of someone else', async () => {
    const someone = await personWithoutPage(STUDENT)
    const url = await filesUrl(someone)
    const statusOf = async ({ request }: typeof someone, headers = {}) =>
      (await request.get(url, { headers })).status()
    expect(await statusOf(await personWithoutPage())).toBe(401)
    // A page says whose files it shows, in case someone else has signed in since.
    expect(await statusOf(someone, { 'Scamper-Account': 'somebody else' })).toBe(401)
    const { user } = await ask<{ user: { id: string } }>(
      someone, 'GET', `${SCAMPER_URL}/api/auth/get-session`)
    expect(await statusOf(someone, { 'Scamper-Account': user.id })).toBe(200)
  })

  test('does nothing that a page of another site asks for (#985)', async () => {
    const someone = await personWithoutPage(STUDENT)
    await putFile(someone, 'mine.scm', 'mine')
    const url = await fileUrl(someone, 'mine.scm')
    // On a host of the same domain, for which a browser sends the session along.
    const origin = SCAMPER_URL.replace('://', '://other.')
    expect(await save(someone, url, 'theirs', { origin })).toBe(403)
    expect((await someone.request.delete(url, { headers: { origin } })).status()).toBe(403)
    const read = await someone.request.get(url, { headers: { 'Sec-Fetch-Site': 'same-site' } })
    expect(read.status()).toBe(403)
    expect(await storedIn(someone, 'mine.scm')).toBe('mine')
  })

  // For longer than it takes to check on a page.
  test('holds a live socket open', async () => {
    expect(await script('live-check', [SCAMPER_URL, addressOf(STUDENT), '0.7'], STUDENT))
      .toContain('It stayed open')
  })
})
