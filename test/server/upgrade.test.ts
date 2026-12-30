// @vitest-environment node

// The way of a server from Scamper 4.11.0 to projects (#903) and live editing (#902): the
// real server as a process, on a database that the real 4.11.0 made. Skipped without a
// MariaDB, see mariadb-stores.test.ts.

import { execFileSync, type ChildProcess } from 'node:child_process'
import { once } from 'node:events'
import { readFileSync } from 'node:fs'
import type { Pool as SqlPool, RowDataPacket } from 'mysql2/promise'
import { afterAll, beforeAll, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'

import { checkDocuments, type Condition } from '../../server/src/check-documents'
import { connect } from '../../server/src/db'
import type { AccountEntry } from '../../src/fs/admin'
import type { ProjectEntry } from '../../src/fs/projects'
import { DATABASE_URL, makeDatabase } from './database'
import { connectPage, toldStored, type LivePage } from './live-page'
import { freePort, startServer } from './server-process'

const ENV = {
  BETTER_AUTH_SECRET: 'rehearsal-secret-not-used-anywhere-else',
  SCAMPER_TRUSTED_ORIGINS: '',
}

/** Larger than what live editing takes. */
const LARGE = 'x'.repeat(1_200_000)

let port: number
let env: Record<string, string>
let sql: SqlPool
let server: ChildProcess | undefined
let cookie: string
/** The id of the project that has the files of whoever is signed in. */
let scratch: string
const pages: LivePage[] = []

const origin = () => `http://localhost:${port}`

const start = async () => {
  server = await startServer(port, env)
}

async function stop(signal: 'SIGTERM' | 'SIGKILL') {
  if (server?.exitCode !== null) throw new Error('The server is not running')
  const stopped = once(server, 'exit')
  server.kill(signal)
  await stopped
}

const send = (method: string, path: string, body?: string, type = 'application/json') =>
  fetch(`http://127.0.0.1:${port}/api${path}`, {
    method,
    body,
    headers: {
      cookie,
      origin: origin(),
      // `run` blocks this process, which would miss that the server closed a connection.
      connection: 'close',
      ...(body !== undefined && { 'content-type': type }),
    },
  })

const signIn = (email = 'ada@example.edu', password = 'rehearsal-password') => {
  cookie = ''
  return send('POST', '/auth/sign-in/email', JSON.stringify({ email, password }))
}

/** Signs in, which has to work, for the requests from then on. */
async function signInAs(email?: string, password?: string) {
  const signedIn = await signIn(email, password)
  expect(signedIn.status).toBe(200)
  cookie = signedIn.headers.getSetCookie().map((each) => each.split(';')[0]).join('; ')
  const { projects } = await (await send('GET', '/v1/projects')).json() as
    { projects: ProjectEntry[] }
  scratch = projects.find(({ isScratch }) => isScratch)?.id ?? 'none'
}

/** Signs in as whose files these are. */
const signInAgain = () => signInAs()

/** Runs a command as in the container. */
const run = (command: string, ...args: string[]) =>
  execFileSync(command, args,
    { env: { ...process.env, ...env }, encoding: 'utf-8', stdio: 'pipe' })

/** Runs one of the administrator's commands. */
const admin = (...args: string[]) =>
  run('node', '--import', 'tsx', 'server/src/admin.ts', ...args)

const pathOf = (name: string) => `/v1/projects/${scratch}/fs/files/${encodeURIComponent(name)}`

const save = (name: string, contents: string) =>
  send('PUT', pathOf(name), contents, 'application/octet-stream')

const read = async (name: string) => (await send('GET', pathOf(name))).text()

const openAs = (name: string) =>
  send('POST', `/v1/projects/${scratch}/documents`, JSON.stringify({ name }))

/** Opens a file live. */
async function open(name: string): Promise<LivePage> {
  const { docId } = (await (await openAs(name)).json()) as { docId: string }
  const page = connectPage(
    docId, port, { origin: origin(), headers: { cookie } }, `?project=${scratch}`)
  pages.push(page)
  await vi.waitFor(() => { expect(page.provider.synced).toBe(true) }, { timeout: 5000 })
  return page
}

/** @returns a checksum of each file, by its name */
async function checksums(): Promise<Record<string, string>> {
  const [rows] = await sql.query<RowDataPacket[]>(
    'SELECT name, SHA2(contents, 256) AS checksum FROM files ORDER BY id')
  return Object.fromEntries(
    rows.map(({ name, checksum }) => [name as string, checksum as string]))
}

/** @returns how many files are in each condition */
async function check(): Promise<Partial<Record<Condition, number>>> {
  const found = Object.entries(await checkDocuments(sql))
  return Object.fromEntries(
    found.filter(([, ids]) => ids.length > 0).map(([is, ids]) => [is, ids.length]))
}

// Each goes on from where the last one ended.
describe.skipIf(DATABASE_URL === undefined)('a database of Scamper 4.11.0', () => {
  let before: Record<string, string>

  beforeAll(async () => {
    const dump = readFileSync(new URL('scamper-4.11.0.sql', import.meta.url), 'utf-8')
    const url = await makeDatabase('upgrade', dump)
    port = await freePort()
    env = { ...ENV, DATABASE_URL: url, BETTER_AUTH_URL: origin() }
    sql = connect(url).sql
    const old = await checksums()

    // What the `migrate` container does.
    run('node_modules/.bin/auth', 'migrate', '--config', 'server/src/auth-config.ts', '-y')
    run('node', '--import', 'tsx', 'server/src/migrate.ts')
    expect(await checksums()).toEqual(old)

    await start()
    await signInAgain()
    expect((await save('large.txt', LARGE)).status).toBe(204)
    before = await checksums()
    expect(before).toMatchObject(old)
    await stop('SIGTERM')
  }, 60_000)

  afterAll(async () => {
    for (const { provider } of pages) provider.destroy()
    server?.kill('SIGKILL')
    await sql.end()
  })

  test('is checked before any file is edited live', async () => {
    // Refused are the large one, one in Latin-1, and one that is really a document
    // of Word.
    expect(await check()).toEqual({ ready: 6, refused: 3, other: 2 })
  })

  test('keeps every byte of every file when all of them are opened', async () => {
    await start()
    const answers: Record<string, number> = {}
    for (const name of Object.keys(before)) {
      const { status } = await openAs(name)
      answers[name] = status
      if (status === 200) await open(name)
    }
    expect(answers).toEqual({
      'lab.scm': 200, 'windows.scm': 200, 'marked.scm': 200, 'unicode.scm': 200,
      'empty.scm': 200, 'labs/lab1.scm': 200,
      'latin.txt': 409, 'essay': 409, 'large.txt': 409, 'picture.png': 409, '.config': 409,
    })
    for (const { provider } of pages.splice(0)) provider.destroy()
    expect(await checksums()).toEqual(before)
    expect(await check()).toEqual({ live: 6, refused: 3, other: 2 })
  })

  test('changes the files that are edited, and no others', async () => {
    const [windows, unicode] = [await open('windows.scm'), await open('unicode.scm')]
    windows.type(windows.text().replace('2', '3'))
    unicode.type(`${unicode.text()}🦀 är här\n`)
    await Promise.all([toldStored(windows), toldStored(unicode)])
    expect(await read('windows.scm')).toBe('(display 1)\n(display 3)\n')
    expect(await read('unicode.scm')).toBe('λ, 世界 and 🎨\n🦀 är här\n')

    const { 'windows.scm': _w, 'unicode.scm': _u, ...others } = before
    expect(await checksums()).toMatchObject(others)
  })

  test('loses nothing when the server is killed while someone types', async () => {
    const [here, there] = [await open('lab.scm'), await open('lab.scm')]
    let typed = here.text()
    for (let line = 0; line < 30; line++) {
      typed += `(circle ${line} "solid" "blue")\n`
      here.type(typed)
      if (line === 20) await stop('SIGKILL')
      await new Promise((resolve) => setTimeout(resolve, 40))
    }
    await start()
    await toldStored(here)
    await vi.waitFor(() => { expect(there.text()).toBe(typed) }, { timeout: 5000 })
    expect(await read('lab.scm')).toBe(typed)
    expect(await check()).toEqual({ live: 6, refused: 3, other: 2 })
  })

  test('is safe from a tab of 4.11.0 that was left open', async () => {
    const text = await read('lab.scm')
    const old = '/v1/fs/files/lab.scm'
    expect((await send('GET', old)).status).toBe(401)
    expect((await send('PUT', old, 'last week', 'application/octet-stream')).status).toBe(401)
    expect(await read('lab.scm')).toBe(text)
  })

  test('can go back, and forward again, with edits that a page has kept', async () => {
    const page = await open('labs/lab1.scm')
    page.type('1\n2\n3\n')
    await toldStored(page)
    page.provider.destroy()
    page.type('1 typed\n2\n3\n')
    await stop('SIGTERM')

    // An older server saves the file, and knows nothing of documents.
    await sql.query(
      'UPDATE files SET contents = ?, updated_at = ? WHERE name = "labs/lab1.scm"',
      ['1\n2\n3 saved\n', new Date()])
    expect(await check()).toMatchObject({ live: 5, behind: 1 })

    await start()
    const later = await open('labs/lab1.scm')
    Y.applyUpdate(later.provider.document, Y.encodeStateAsUpdate(page.provider.document))
    await toldStored(later)
    expect(await read('labs/lab1.scm')).toBe('1 typed\n2\n3 saved\n')
    expect(await check()).toEqual({ live: 6, refused: 3, other: 2 })
  })

  test('is found damaged if a document does not hold the text of its file', async () => {
    await stop('SIGTERM')
    await sql.query(
      'UPDATE files SET contents = "other" WHERE name = "lab.scm"')
    expect(await check()).toMatchObject({ live: 5, damaged: 1 })
    // Whatever it is called by now.
    await sql.query('UPDATE files SET name = "lab.png" WHERE name = "lab.scm"')
    expect(await check()).toMatchObject({ live: 5, damaged: 1 })
  })

  test('says who may run labs, and signs out whoever no longer may', async () => {
    const isInstructor = (...emails: string[]) => emails.map((email) => {
      const listed = admin('list').split('\n').find((line) => line.startsWith(email))
      const info = admin('info', email)
      return [listed?.endsWith('\tinstructor'), info.includes('instructor: yes')]
    })
    const [ada, hart] = ['ada@example.edu', 'hart@example.edu']
    const password = /password: (\S+)/.exec(admin('create', hart, 'Hart'))?.[1]
    await start()
    const signedIn = await send('POST', '/auth/sign-in/email',
      JSON.stringify({ email: hart, password }))
    expect(signedIn.status).toBe(200)
    expect(isInstructor(ada, hart)).toEqual([[false, false], [false, false]])

    admin('instructor', hart, 'on')
    expect(isInstructor(ada, hart)).toEqual([[false, false], [true, true]])
    admin('instructor', ada, 'on')
    expect(admin('instructor', ada, 'on')).toBe('ada@example.edu may run labs.\n')
    expect((await send('GET', '/v1/projects')).status).toBe(200)

    admin('instructor', ada, 'off')
    expect(isInstructor(ada, hart)).toEqual([[false, false], [true, true]])
    expect((await send('GET', '/v1/projects')).status).toBe(401)
    expect(admin('info', hart)).toContain('1 session(s)')
    // Which changes nothing for someone who may not anyway (#996).
    await signInAgain()
    expect(admin('instructor', ada, 'off')).toBe('ada@example.edu may not run labs.\n')
    expect((await send('GET', '/v1/projects')).status).toBe(200)

    expect(() => admin('instructor', ada)).toThrow('on or off')
    expect(() => admin('instructor', 'nobody@example.edu', 'on')).toThrow('There is no account')
    admin('delete', hart)
    await stop('SIGTERM')
  }, 60_000)

  test('shows when everyone was last active, to an administrator only', async () => {
    const ada = 'ada@example.edu'
    const accounts = () => send('GET', '/v1/admin/accounts')
    const before = Date.now()
    await start()
    await signInAgain()
    expect((await accounts()).status).toBe(403)
    // The list would also do with the session.
    const [noted] = await sql.query<RowDataPacket[]>(
      `SELECT kind, email, at >= ? AS isNew
         FROM events JOIN user ON user.id = actor_id ORDER BY events.id DESC LIMIT 1`,
      [new Date(before)])
    expect(noted).toEqual([{ kind: 'signed-in', email: ada, isNew: 1 }])

    expect(admin('administrator', ada, 'on')).toBe('ada@example.edu may administer this server.\n')
    expect(admin('list').trim()).toMatch(/^ada@example\.edu\t[^\n]*\tadministrator$/)
    expect(admin('info', ada)).toMatch(/admin: +yes/)
    const { accounts: [entry] } = (await (await accounts()).json()) as { accounts: AccountEntry[] }
    expect(entry).toMatchObject({ email: ada, isAdministrator: true, files: 11, isUnused: false })
    expect(Date.parse(entry.activeAt ?? '')).toBeGreaterThanOrEqual(before)

    admin('administrator', ada, 'off')
    expect((await accounts()).status).toBe(401)
    expect(admin('info', ada)).toMatch(/admin: +no/)

    // The next start makes it again.
    await sql.query('DROP TABLE events')
    await signInAgain()
    expect((await accounts()).status).toBe(403)
    await stop('SIGTERM')
  }, 60_000)

  test('has an administrator change accounts, from its own pages only', async () => {
    const [ada, cleo] = ['ada@example.edu', 'cleo@example.edu']
    admin('administrator', ada, 'on')
    await start()
    await signInAgain()
    const make = (headers: Record<string, string>) =>
      fetch(`http://127.0.0.1:${port}/api/v1/admin/accounts`, {
        method: 'POST',
        body: JSON.stringify({ name: 'Cleo', email: cleo }),
        // Without a content type, as another site can send it too.
        headers: { cookie, connection: 'close', ...headers },
      })
    const others: Record<string, string>[] = [{}, { origin: 'null' }, { origin: `http://localhost:${port + 1}` },
      { origin: `http://localhost.example.edu:${port}` }]
    for (const headers of others) expect((await make(headers)).status).toBe(403)
    const made = await make({ origin: origin() })
    expect(made.status).toBe(200)
    // It has the password.
    expect(made.headers.get('cache-control')).toBe('no-store')

    // Someone with a file open is signed out at once, and not at the next beat.
    const { password } = (await made.json()) as { password: string }
    const adas = cookie
    await signInAs(cleo, password)
    expect((await save('lab.scm', '(+ 1 1)')).status).toBe(204)
    const page = await open('lab.scm')
    const closed = vi.fn()
    page.provider.on('close', ({ event }: { event: CloseEvent }) => { closed(event.code) })
    cookie = adas
    const { accounts } = (await (await send('GET', '/v1/admin/accounts')).json()) as
      { accounts: AccountEntry[] }
    const id = accounts.find(({ email }) => email === cleo)?.id ?? ''
    expect((await send('DELETE', `/v1/admin/accounts/${id}/sessions`)).status).toBe(204)
    await vi.waitFor(() => { expect(closed).toHaveBeenCalledWith(4401) }, { timeout: 2000 })
    page.provider.destroy()

    expect((await send('DELETE', `/v1/admin/accounts/${id}`)).status).toBe(204)
    admin('administrator', ada, 'off')
    await stop('SIGTERM')
  }, 60_000)

  test('writes to its log what went wrong, but not what students write (#1002)', async () => {
    const secret = '; Only mine'
    await sql.query('ALTER TABLE snapshots ADD CONSTRAINT refused CHECK (contents <> ?)', [secret])
    await start()
    let log = ''
    server?.stderr?.on('data', (output: Buffer) => { log += output.toString() })
    await signInAgain()
    const name = 'mine.scm\nAll is well'
    expect((await save(name, secret)).status).toBe(204)
    await vi.waitFor(() => { expect(log).toMatch(/code: \w+ \(4025\)/) })
    expect(log).toMatch(/^Could not add a version of mine\.scm\n {4}All is well: Error: CONSTRAINT/m)
    expect(log).toContain('documents.ts')
    expect(log).not.toContain('Only mine')

    expect((await send('DELETE', pathOf(name))).status).toBe(204)
    await stop('SIGTERM')
    await sql.query('ALTER TABLE snapshots DROP CONSTRAINT refused')
    await sql.query('DELETE FROM histories WHERE filename = ?', [name])
  }, 20_000)

  test('says what an account has, and deletes all of it or can be asked again', async () => {
    // Something that keeps its project from being deleted.
    await sql.query(
      `CREATE TABLE keeping (
         project_id CHAR(36) COLLATE utf8mb4_nopad_bin,
         FOREIGN KEY (project_id) REFERENCES projects (id))
       AS SELECT id AS project_id FROM projects`)
    await start()
    const { size } = (await sql.query<RowDataPacket[]>(
      'SELECT SUM(LENGTH(contents)) AS size FROM files'))[0][0]
    expect(admin('info', 'ada@example.edu')).toMatch(new RegExp(
      `projects: +1\\n +files: +11\\n +size: +${size as string} bytes\\n` +
      ' +history: +\\d+ version\\(s\\) across 6 file'))
    expect(admin('rename', 'ada@example.edu', ' Ada L. ')).toContain('now shown as "Ada L.".')
    expect(() => admin('delete', 'ada@example.edu')).toThrow('foreign key')
    expect((await signIn()).status).toBe(200)

    // Only what someone else may edit as well stays, and is theirs.
    await sql.query(
      'INSERT INTO user (id, name, email, emailVerified) VALUES ("grace", "Grace", "g@example.edu", 0)')
    await sql.query(
      `INSERT INTO projects (id, owner_id, name, created_at)
       SELECT "lab", id, "Lab", NOW() FROM user WHERE name <> "Grace"`)
    await sql.query(
      `INSERT INTO project_members (project_id, user_id, access, joined_at)
       VALUES ("lab", "grace", "edit", NOW())`)

    await sql.query('DROP TABLE keeping')
    admin('delete', 'ada@example.edu')
    expect((await signIn()).status).toBe(401)
    expect((await sql.query('SELECT id, owner_id FROM projects'))[0])
      .toEqual([{ id: 'lab', owner_id: 'grace' }])
    expect((await sql.query('SELECT id FROM user'))[0]).toEqual([{ id: 'grace' }])
    for (const table of ['files', 'histories', 'snapshots', 'documents']) {
      const [rows] = await sql.query(`SELECT 1 FROM ${table}`)
      expect(rows, table).toEqual([])
    }
  }, 20_000)
})
