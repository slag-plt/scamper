// @vitest-environment node

// What the server's log leaves out (#1002). With a real MariaDB (which is skipped without
// one, see mariadb-stores.test.ts), also what a query that fails leaves in it.

import { inspect } from 'node:util'

import { describe, expect, test, vi } from 'vitest'

import { forLog, keepClean } from '../../server/src/clean-log'
import { connect } from '../../server/src/db'
import { DATABASE_URL } from './database'

/** An error like those of mysql2. */
const failed = (message: string, more: object = {}) =>
  Object.assign(new Error(message), {
    code: 'ER_LOCK_WAIT_TIMEOUT', errno: 1205, sql: 'INSERT INTO files VALUES ("secret")', ...more,
  })

describe('the log of the server', () => {
  test('says what went wrong, and where, but not in which query', () => {
    const text = forLog(failed('Lock wait timeout exceeded'))
    expect(text).toMatch(/^Error: Lock wait timeout exceeded\n {4,}at /)
    expect(text).toContain('clean-log.test.ts')
    expect(text).toContain('\n    code: ER_LOCK_WAIT_TIMEOUT (1205)')
    expect(text).not.toContain('secret')
  })

  test('says so too of what caused an error, or of several at once', () => {
    const cause = failed('Disk full')
    for (const error of [
      new Error('Could not save', { cause: new Error('Tried four times', { cause }) }),
      new AggregateError([new Error('Timed out'), cause], 'Could not save'),
    ]) {
      expect(inspect(error)).toContain('secret')
      const text = forLog(error)
      expect(text).toContain('Could not save')
      expect(text).toContain('Disk full')
      expect(text).not.toContain('secret')
    }
  })

  test('does without a number if there is none', () => {
    expect(forLog(Object.assign(new Error('No'), { code: 'ERR_NO' }))).toContain('code: ERR_NO (-)')
    expect(forLog(Object.assign(new Error('No'), { code: null }))).not.toContain('code')
  })

  test('comes to an end with errors that caused each other', () => {
    const [one, other] = [new Error('one'), new Error('other')]
    one.cause = other
    other.cause = one
    expect(forLog(one)).toContain('because of Error: other')
  })

  test('has a message that came after the stack', () => {
    const error = new Error('before')
    // Which is written when it is first asked for.
    expect(error.stack).toContain('before')
    error.message = 'after'
    expect(forLog(error)).toMatch(/^after\n {4}Error: before\n/)
  })

  test('lets no text pass for an entry of its own, or change the terminal', () => {
    const name = 'a.scm\r\nServer listening\u001b[2J\u009b1m\u2028\u202e'
    const texts = [forLog(name), forLog(new Error(name)), forLog(`Could not save ${name}`)]
    for (const text of texts) {
      expect(text).toContain('a.scm\\u000d\n    Server listening\\u001b[2J\\u009b1m\\u2028\\u202e')
      expect(text.split('\n').slice(1).every((line) => line.startsWith('    '))).toBe(true)
    }
  })

  test('leaves other text as it is', () => {
    expect(forLog('Größe: 100 % 👩🏽\u200d💻')).toBe('Größe: 100 % 👩🏽\u200d💻')
    expect(forLog(undefined)).toBe('undefined')
    expect(forLog({ a: 1 })).toBe('{ a: 1 }')
    // Nobody writes such a thing, but it would have all of the error.
    expect(forLog({ error: failed('Disk full') })).toBe('{ error: [Error] }')
  })

  test('has all that is given, also with what looks like a format in it', () => {
    const [error, warn] = [vi.fn(), vi.fn()]
    const log = { error, warn }
    keepClean(log)
    log.error('Could not save 100%s.scm:', failed('Disk full'), 5)
    log.warn('Document is behind')
    const [format, text] = error.mock.calls[0] as string[]
    expect(format).toBe('%s')
    expect(text).toMatch(/^Could not save 100%s\.scm: Error: Disk full\n[^]* 5$/)
    expect(text).not.toContain('secret')
    expect(warn).toHaveBeenCalledExactlyOnceWith('%s', 'Document is behind')
  })

  test.skipIf(DATABASE_URL === undefined)('has no value of a query that MariaDB refuses', async () => {
    const { sql, pool } = connect(DATABASE_URL ?? '')
    try {
      const query: [string, string[]] = ['SELECT ? FROM no_such_table', ['secret']]
      const viaPromise = await sql.query(...query).catch((error: unknown) => error)
      const viaCallback = await new Promise((resolve) => { pool.query(...query, resolve) })
      for (const error of [viaPromise, viaCallback]) {
        expect(inspect(error)).toContain('secret')
        const text = forLog(error)
        expect(text).toContain('no_such_table')
        expect(text).toContain('ER_NO_SUCH_TABLE')
        expect(text).toContain('\n        at ')
        expect(text).not.toContain('secret')
      }
    } finally {
      await sql.end()
    }
  })
})
