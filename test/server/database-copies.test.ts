// @vitest-environment node

// Copies of the database that administrators download (#920), with a stand-in for
// mariadb-dump that can also break off. That server-restore takes a real one is tested by
// CI's `server-smoke` job.

import { ChildProcess, spawn } from 'node:child_process'
import { once } from 'node:events'
import { chmodSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { delimiter, join } from 'node:path'
import { buffer } from 'node:stream/consumers'
import { gunzipSync } from 'node:zlib'

import type { Pool as SqlPool } from 'mysql2/promise'
import {
  afterAll,
  afterEach,
  beforeAll,
  beforeEach,
  describe,
  expect,
  test,
  vi,
} from 'vitest'

import { createAccount } from '../../server/src/accounts'
import { DatabaseCopies } from '../../server/src/database-copies'
import { DATABASE_URL, databaseWithAccounts } from './database'
import { ORIGIN, SECRET } from './memory-auth'
import { freePort, startServer } from './server-process'

// So that one test can have it fail.
vi.mock('node:child_process', async (original) => {
  const actual = await original<typeof import('node:child_process')>()
  return { ...actual, spawn: vi.fn(actual.spawn) }
})

/** Does what the file `how` beside it says. */
const STAND_IN = `#!/bin/sh
cd "$(dirname "$0")"
echo $$ > pid
case "$(cat how)" in
  whole) echo "$MYSQL_PWD $*"; echo '-- Dump completed' ;;
  broken) seq 100000; exit 2 ;;
  refused) exit 2 ;;
  endless) exec yes ;;
  silent) exec sleep 60 ;;
  late) sleep 1; exec yes ;;
  slow) for i in 1 2 3 4 5; do echo $i; sleep 0.1; done ;;
esac
`

let folder: string
let path: string

type How = 'whole' | 'broken' | 'refused' | 'endless' | 'silent' | 'late' | 'slow'

/** Says what the next ones do, and forgets the last one that ran. */
const dumpIs = (how: How) => {
  writeFileSync(join(folder, 'how'), how)
  rmSync(join(folder, 'pid'), { force: true })
}

const hasBegun = () => existsSync(join(folder, 'pid'))

/** Waits until the last one that ran is over. */
const dumpHasEnded = () => vi.waitFor(() => {
  const pid = Number(readFileSync(join(folder, 'pid'), 'utf-8'))
  expect(() => process.kill(pid, 0)).toThrow('ESRCH')
}, 5000)

beforeAll(() => {
  folder = mkdtempSync(join(tmpdir(), 'scamper-copies-'))
  path = `${folder}${delimiter}${process.env.PATH ?? ''}`
  writeFileSync(join(folder, 'mariadb-dump'), STAND_IN)
  chmodSync(join(folder, 'mariadb-dump'), 0o755)
})
afterAll(() => { rmSync(folder, { recursive: true }) })

describe('a copy', () => {
  let copies: DatabaseCopies

  beforeEach(() => {
    vi.stubEnv('PATH', path)
    vi.spyOn(console, 'error').mockReturnValue()
    copies = new DatabaseCopies('mysql://scamper:p%40ss@db:3307/files')
  })
  afterEach(() => {
    vi.unstubAllEnvs()
    vi.restoreAllMocks()
  })

  const begin = async () => {
    const copy = await copies.begin()
    if (copy === undefined) throw new Error('There is another one')
    return copy
  }

  test('is what mariadb-dump writes, which gets the password in private', async () => {
    dumpIs('whole')
    const text = gunzipSync(await buffer(await begin())).toString()
    expect(text).toBe('p@ss --host=db --port=3307 --user=scamper --skip-ssl ' +
      '--single-transaction --hex-blob --max-allowed-packet=1G --databases files\n' +
      '-- Dump completed\n')
  })

  // One that does not check the certificate would do without TLS if there is none.
  test.each([
    ['?ssl={}', '--ssl'],
    ['?ssl={"rejectUnauthorized":false}', '--ssl'],
    ['?ssl=false', '--skip-ssl'],
    ['?charset=utf8mb4', '--skip-ssl'],
  ])('is encrypted if the address of the database asks for that: %s', async (query, option) => {
    dumpIs('whole')
    copies = new DatabaseCopies(`mysql://scamper:secret@db:3307/files${query}`)
    const [said] = gunzipSync(await buffer(await begin())).toString().split('\n')
    expect(said.split(' ').filter((each) => each.includes('ssl'))).toEqual([option])
    expect(said).toMatch(/--databases files$/)
  })

  test('does not look like a whole one if it breaks off', async () => {
    dumpIs('broken')
    const copy = await begin()
    const parts: Buffer[] = []
    await expect((async () => {
      for await (const part of copy) parts.push(part as Buffer)
    })()).rejects.toThrow('mariadb-dump ended with 2')
    expect(() => gunzipSync(Buffer.concat(parts))).toThrow('unexpected end of file')
  })

  test('is refused if mariadb-dump writes nothing, or is not there', async () => {
    dumpIs('refused')
    await expect(copies.begin()).rejects.toThrow('mariadb-dump ended with 2')
    vi.stubEnv('PATH', join(folder, 'nowhere'))
    await expect(copies.begin()).rejects.toThrow('ENOENT')
    // Neither keeps the next one from being made.
    vi.stubEnv('PATH', path)
    dumpIs('whole')
    await buffer(await begin())
  })

  test('is refused if there can be no other process, which does not keep the next', async () => {
    // As Node does with too many files open, and with too little memory.
    vi.mocked(spawn).mockImplementationOnce(() => {
      const none = new ChildProcess()
      process.nextTick(() => { none.emit('error', new Error('spawn EMFILE')) })
      return none
    }).mockImplementationOnce(() => { throw new Error('spawn ENOMEM') })
    await expect(copies.begin()).rejects.toThrow()
    await expect(copies.begin()).rejects.toThrow('spawn ENOMEM')
    dumpIs('whole')
    await buffer(await begin())
  })

  test('is made alone, and ends as soon as nobody wants it', async () => {
    dumpIs('endless')
    const copy = await begin()
    expect(await copies.begin()).toBeUndefined()
    copy.destroy()
    await dumpHasEnded()
    dumpIs('whole')
    await buffer(await begin())
  })

  test('ends if nothing of it moves, but not for taking long', async () => {
    copies = new DatabaseCopies('mysql://db/files', 300)
    dumpIs('silent')
    await expect(copies.begin()).rejects.toThrow('nothing of it moved')
    await dumpHasEnded()
    // Whose reader does not go on.
    dumpIs('endless')
    const [error] = await once(await begin(), 'error') as [Error]
    expect(error.message).toBe('nothing of it moved for too long')
    await dumpHasEnded()
    dumpIs('slow')
    expect(gunzipSync(await buffer(await begin())).toString()).toBe('1\n2\n3\n4\n5\n')
  })
})

describe.skipIf(DATABASE_URL === undefined)('a server', () => {
  const PASSWORD = 'the-password-of-root'
  let sql: SqlPool
  let server: ChildProcess
  let root: string
  let cookie: string

  beforeAll(async () => {
    const database = await databaseWithAccounts('database_copies')
    ;({ sql } = database)
    const email = 'root@example.edu'
    const { id } = await createAccount(database.auth, email, 'Root', PASSWORD)
    await sql.query('INSERT INTO administrators (user_id) VALUES (?)', [id])

    const port = await freePort()
    root = `http://127.0.0.1:${port}/api`
    server = await startServer(port, {
      DATABASE_URL: database.url, BETTER_AUTH_SECRET: SECRET, BETTER_AUTH_URL: ORIGIN, PATH: path,
    })
    const signedIn = await fetch(`${root}/auth/sign-in/email`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json', Origin: ORIGIN },
      body: JSON.stringify({ email, password: PASSWORD }),
    })
    cookie = signedIn.headers.getSetCookie().map((each) => each.split(';')[0]).join('; ')
  })
  afterAll(async () => {
    server.kill('SIGKILL')
    await sql.end()
  })

  const ask = (password: string, signal?: AbortSignal) =>
    fetch(`${root}/v1/admin/database/copy`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json', Origin: ORIGIN, Cookie: cookie },
      body: JSON.stringify({ password }),
      signal,
    })

  test('sends one to whoever knows their password', async () => {
    dumpIs('whole')
    const refused = await ask('wrong')
    expect([refused.status, await refused.json()])
      .toEqual([400, { error: 'That is not your password.' }])
    expect(hasBegun()).toBe(false)

    const reply = await ask(PASSWORD)
    expect(reply.status).toBe(200)
    expect(reply.headers.get('Content-Type')).toBe('application/gzip')
    expect(reply.headers.get('Cache-Control')).toBe('no-store')
    expect(gunzipSync(Buffer.from(await reply.arrayBuffer())).toString())
      .toContain('\n-- Dump completed\n')
  })

  test('breaks the reply off if the copy does, and goes on', async () => {
    dumpIs('broken')
    const reply = await ask(PASSWORD)
    expect(reply.status).toBe(200)
    await expect(reply.arrayBuffer()).rejects.toThrow('terminated')
    expect((await fetch(`${root}/v1/health`)).status).toBe(200)
  })

  test('ends one whose page is closed, and then has time for another', async () => {
    dumpIs('endless')
    const page = new AbortController()
    expect((await ask(PASSWORD, page.signal)).status).toBe(200)
    expect((await ask(PASSWORD)).status).toBe(409)
    page.abort()
    await dumpHasEnded()
  })

  test('ends one whose page is closed before there is any of it', async () => {
    dumpIs('late')
    const page = new AbortController()
    const asked = ask(PASSWORD, page.signal)
    await vi.waitFor(() => { expect(hasBegun()).toBe(true) })
    page.abort()
    await expect(asked).rejects.toThrow('aborted')
    await dumpHasEnded()
  })

  // Last, since there is no server after that.
  test('ends one as it is stopped', async () => {
    dumpIs('endless')
    const reply = await ask(PASSWORD)
    expect(reply.status).toBe(200)
    server.kill('SIGTERM')
    expect(await once(server, 'exit')).toEqual([0, null])
    await expect(reply.arrayBuffer()).rejects.toThrow('terminated')
    await dumpHasEnded()
  })
})
