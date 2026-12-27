// @vitest-environment node

// The notice for everyone (#920), in memory and against a real MariaDB (which is skipped
// without one, see mariadb-stores.test.ts). That only administrators set it is tested with
// all that they do, in admin-routes.test.ts.

import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'

import { API_ROOT, route, type Stores } from '../../server/src/api'
import type { Auth } from '../../server/src/auth'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import { memoryStores } from '../../server/src/store'
import type { Notice } from '../../src/fs/notice'
import { DATABASE_URL, databaseWithAccounts } from './database'

const NOW = '2026-12-27T14:00:00.000Z'
const IN_AN_HOUR = '2026-12-27T15:00:00.000Z'

describe.each([
  ['in memory', false],
  ['in MariaDB', true],
])('the notice %s', (_, isMariaDb) => {
  describe.skipIf(isMariaDb && DATABASE_URL === undefined)('', () => {
    let sql: SqlPool
    let auth: Auth
    let stores: Stores

    beforeAll(async () => {
      if (!isMariaDb) return
      ({ sql, auth } = await databaseWithAccounts('notice'))
      await sql.query('INSERT INTO user (id, name, email, emailVerified) VALUES ("root", "Root", "r", 1)')
      await sql.query('INSERT INTO administrators (user_id) VALUES ("root")')
    })
    afterAll(async () => { if (isMariaDb) await sql.end() })

    beforeEach(async () => {
      vi.useFakeTimers({ toFake: ['Date'], now: new Date(NOW) })
      if (isMariaDb) {
        await sql.query('DELETE FROM notice')
        await sql.query('DELETE FROM events')
        stores = mariaDbStores(sql, auth)
      } else {
        stores = memoryStores(['root'])
      }
    })
    afterEach(() => {
      vi.useRealTimers()
      vi.restoreAllMocks()
    })

    const send = (method: string, path: string, userId: string | null, body?: unknown) => route(
      { method, path: API_ROOT + path, body, isFromSite: true, now: new Date(), userId }, stores)

    const set = (body?: object) => send('PUT', '/admin/notice', 'root', body)
    const remove = () => send('DELETE', '/admin/notice', 'root')

    /** @returns what a page hears of someone who is not signed in */
    async function heard(): Promise<Notice | undefined> {
      const { status, body } = await send('GET', '/health', null)
      expect([status, body]).toMatchObject([200, { status: 'ok' }])
      return (body as { notice?: Notice }).notice
    }

    /** @returns what the log has, the newest first */
    const noted = async () => (await stores.log.list({})).entries.map(
      ({ kind, actor, detail }) => [kind, (actor as { id: string } | null)?.id, detail])

    test('is there for everyone until it is removed', async () => {
      expect(await heard()).toBeUndefined()
      expect(await set({ text: 'Down on Friday' })).toEqual({ status: 204 })
      expect(await heard()).toEqual({ text: 'Down on Friday', at: NOW, endsAt: null })
      expect(await remove()).toEqual({ status: 204 })
      expect(await heard()).toBeUndefined()
      expect(await noted()).toEqual([
        ['notice-removed', 'root', 'Down on Friday'], ['notice-set', 'root', 'Down on Friday'],
      ])
    })

    test('replaces the last one', async () => {
      await set({ text: 'Down on Friday', endsAt: IN_AN_HOUR })
      vi.setSystemTime('2026-12-27T14:30:00.000Z')
      await set({ text: 'Down on Monday' })
      expect(await heard())
        .toEqual({ text: 'Down on Monday', at: '2026-12-27T14:30:00.000Z', endsAt: null })
      await remove()
      expect(await heard()).toBeUndefined()
    })

    test('ends by itself, which the log does not note', async () => {
      await set({ text: 'Down today', endsAt: '2026-12-27T16:00:00+01:00' })
      expect(await heard()).toEqual({ text: 'Down today', at: NOW, endsAt: IN_AN_HOUR })
      vi.setSystemTime('2026-12-27T14:59:59.999Z')
      expect(await heard()).toBeDefined()
      vi.setSystemTime(IN_AN_HOUR)
      expect(await heard()).toBeUndefined()
      expect(await remove()).toEqual({ status: 204 })
      expect(await noted()).toEqual([['notice-set', 'root', 'Down today']])
    })

    test('is one line of text, whatever that says', async () => {
      await set({ text: ' <b>Down</b>\r\n on\tFriday \u{1F6E0}\n' })
      expect((await heard())?.text).toBe('<b>Down</b> on Friday \u{1F6E0}')
      await set({ text: '\u{1F6E0}'.repeat(100) })
      expect((await heard())?.text).toBe('\u{1F6E0}'.repeat(100))
    })

    test('does not make the server look dead if it cannot be read', async () => {
      vi.spyOn(stores.notices, 'current').mockRejectedValue(new Error('No such table'))
      const output = vi.spyOn(console, 'error').mockReturnValue()
      expect(await heard()).toBeUndefined()
      expect(output).toHaveBeenCalledOnce()
    })

    test.each([
      ['no text', {}, 'characters'],
      ['nothing at all', undefined, 'characters'],
      ['an empty text', { text: ' \n ' }, 'characters'],
      ['something else', { text: ['Down'] }, 'characters'],
      ['too much text', { text: 'x'.repeat(201) }, 'characters'],
      ['nothing that can be seen', { text: '\u200b\u00ad' }, 'hidden characters'],
      ['a control character', { text: 'Down\u0007' }, 'hidden characters'],
      ['text that turns around', { text: 'Down \u202eon Friday' }, 'hidden characters'],
      ['an end that is over', { text: 'Down', endsAt: NOW }, 'within a year'],
      ['an end that is far off', { text: 'Down', endsAt: '20266-12-27T15:00Z' }, 'within a year'],
      ['an end that is no time', { text: 'Down', endsAt: 'Friday' }, 'within a year'],
      ['an end that is no text', { text: 'Down', endsAt: {} }, 'within a year'],
    ])('stays as it is after %s', async (_, body, why) => {
      await set({ text: 'Still here' })
      const reply = await set(body)
      expect(reply.status).toBe(400)
      expect((reply.body as { error: string }).error).toContain(why)
      expect((await heard())?.text).toBe('Still here')
      expect(await noted()).toHaveLength(1)
    })
  })
})
