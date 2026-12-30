// The scripts of an administrator that check, dump, restore and upgrade the database. They
// replace it, and put back what was there before at the end. Each goes on from the last.

import { mkdtemp, readFile, rm, writeFile } from 'node:fs/promises'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { afterAll, beforeAll, expect, test } from 'vitest'

import {
  ADMIN_URL,
  ADMINISTRATOR,
  ask,
  askDatabase,
  fileUrl,
  inStack,
  LABS_URL,
  personWithoutPage,
  PROJECTS_URL,
  putFile,
  save,
  SCAMPER_URL,
  script,
  storedIn,
  student,
  type Person,
} from '../server'

const STUDENT = student(1)
const FILE = 'scripts.scm'
const TEXT = '(+ 1 2)\n'

/** What an upgrade says once it has compared everything. */
const ALL_THERE = 'Every file and every version is as it was'

let folder: string
let someone: Person

const restore = (dump: string) => script('server-restore', [join(folder, dump)], 'restore\n')

beforeAll(async () => {
  folder = await mkdtemp(join(tmpdir(), 'scamper-e2e-'))
  await script('server-dump', [join(folder, 'before.sql.gz')])
  someone = await personWithoutPage(STUDENT)
  await putFile(someone, FILE, TEXT)
})

afterAll(async () => {
  await restore('before.sql.gz')
  await rm(folder, { recursive: true, force: true })
})

test('accounts are made, with a password that is printed, and given more to do', async () => {
  const password = /^ {2}password: (\S+)$/m
    .exec(await script('user-add', ['new@example.edu', 'Marsh, Cleo']))?.[1]
  const person = await personWithoutPage('new', password)
  const canRunLabsAndAdminister = async () => [
    (await ask<{ isInstructor: boolean }>(person, 'GET', LABS_URL)).isInstructor,
    (await person.request.get(`${ADMIN_URL}/accounts`)).ok(),
  ]
  expect(await canRunLabsAndAdminister()).toEqual([false, false])
  await script('user-instructor', ['new@example.edu', 'on'])
  await script('user-admin', ['new@example.edu', 'on'])
  expect(await canRunLabsAndAdminister()).toEqual([true, true])
  await expect(script('user-chpwd', ['new@example.edu', 'as an argument'])).rejects.toThrow('Usage')
  await script('user-chpwd', ['new@example.edu', '--password'], ' my own \n')
  await personWithoutPage('new', ' my own ')
})

test('doc-check finds a broken document', async () => {
  await script('doc-check')
  await askDatabase(`
    INSERT INTO documents (file_id, doc_id, state, stored_at)
    SELECT id, 'broken', '', updated_at FROM files WHERE name = '${FILE}'`)
  await expect(script('doc-check')).rejects.toMatchObject({ code: 1 })
})

// The broken document is in the dump, and none may be brought back.
test('a dump is restored, and not one that was cut short', async () => {
  const checks = await script('db-checks')
  await script('server-dump', [join(folder, 'whole.sql')])
  const { database } = await ask<{ database: { backupAt: string } }>(
    await personWithoutPage(ADMINISTRATOR), 'GET', `${ADMIN_URL}/overview`)
  expect(database.backupAt).toMatch(/^20/)

  // Which looks like any other until its last line.
  const lines = (await readFile(join(folder, 'whole.sql'), 'utf-8')).trimEnd().split('\n')
  await writeFile(join(folder, 'cut.sql'), `${lines.slice(0, -1).join('\n')}\n`)
  expect(await save(someone, await fileUrl(someone, FILE), 'after the dump')).toBe(204)
  await expect(restore('cut.sql')).rejects.toMatchObject({ code: 1 })
  expect(await storedIn(someone, FILE)).toBe('after the dump')

  await restore('whole.sql')
  // Which has made one of its own.
  const modes = [
    await inStack(`stat -c %a '${join(folder, 'whole.sql')}'`),
    await inStack('stat -c %a "${DUMPS}"'),
    await inStack('stat -c %a "$(ls -t "${DUMPS}"/kept/*.sql.gz | head -n 1)"'),
  ]
  expect(modes, 'only for whoever made them').toEqual(['600', '700', '600'])
  // Nobody is signed in any more.
  expect((await someone.request.get(PROJECTS_URL)).status()).toBe(401)
  someone = await personWithoutPage(STUDENT)
  expect(await storedIn(someone, FILE)).toBe(TEXT)
  expect(await script('db-checks')).toBe(checks)
  await script('doc-check')
})

// By the `mariadb-dump` in the server's image (#920).
test('a copy that an administrator downloaded is restored', async () => {
  const checks = await script('db-checks')
  const { request } = await personWithoutPage(ADMINISTRATOR)
  const copy = await request.post(`${ADMIN_URL}/database/copy`, {
    headers: { origin: SCAMPER_URL }, data: { password: ADMINISTRATOR },
  })
  expect(copy.status()).toBe(200)
  await writeFile(join(folder, 'copy.sql.gz'), await copy.body())
  expect(await save(someone, await fileUrl(someone, FILE), 'after the copy')).toBe(204)

  await restore('copy.sql.gz')
  expect(await storedIn(await personWithoutPage(STUDENT), FILE)).toBe(TEXT)
  expect(await script('db-checks')).toBe(checks)
})

// Its tables are of version 1 (#903).
test('a dump of Scamper 4.11.0 is upgraded, once', async () => {
  const dump = await readFile('test/server/scamper-4.11.0.sql', 'utf-8')
  await writeFile(join(folder, 'old.sql'), `CREATE DATABASE \`scamper\`;\nUSE \`scamper\`;\n${dump}`)
  const dumps = () => inStack('find "${DUMPS}" -name "*-before-version-*.sql.gz" | sort')
  const earlier = await dumps()
  expect(await restore('old.sql')).toContain(ALL_THERE)
  expect(await dumps()).not.toBe(earlier)
  const ada = await personWithoutPage('ada', 'rehearsal-password')
  expect(await storedIn(ada, 'labs/lab1.scm')).toContain('in a folder')
  expect(await script('user-info', ['ada@example.edu'])).toMatch(/files: *10$/m)
  expect(await script('server-up')).not.toContain('Upgrading the database')
})

test('a database that cannot be upgraded stays with the server that it has', async () => {
  const asRoot = (sql: string) => inStack('in_database mariadb -u root', sql)
  const server = () => inStack('compose ps --quiet server')
  const old = await readFile(join(folder, 'old.sql'), 'utf-8')
  // The history of nobody is what cannot be moved.
  await asRoot(`DROP DATABASE \`scamper\`;\n${old}
    SET foreign_key_checks = 0;
    INSERT INTO histories (user_id, filename) VALUES ('nobody', 'a.scm');`)
  const before = { checks: await script('db-checks'), server: await server() }
  await expect(script('server-up')).rejects.toMatchObject({ code: 3 })
  expect({ checks: await script('db-checks'), server: await server() }).toEqual(before)
  expect(await inStack('if [ -e "${UNFINISHED_UPGRADE}" ]; then echo unfinished; fi')).toBe('')

  // That server is of the new version, and would upgrade the database itself.
  await inStack('compose stop server')
  await asRoot("DELETE FROM scamper.histories WHERE user_id = 'nobody';")
  expect(await script('server-up')).toContain(ALL_THERE)
})

test('a database that is newer than the images is refused', async () => {
  await askDatabase('INSERT INTO schema_versions VALUES (99, NOW(), NOW());')
  await expect(script('server-up')).rejects.toMatchObject({ code: 1 })
  const { request } = await personWithoutPage()
  expect((await request.get(`${SCAMPER_URL}/api/v1/health`)).status()).toBe(200)
  await askDatabase('DELETE FROM schema_versions WHERE version = 99;')
})
