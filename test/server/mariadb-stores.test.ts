// @vitest-environment node

// The MariaDB stores, against a real MariaDB.
//
// Skipped unless SCAMPER_TEST_DATABASE_URL is set, so an ordinary `npm test`
// needs no database. CI sets it (see .github/workflows/node.js.yml); locally:
//
//   docker run -d --name scamper-test-db -e MARIADB_ROOT_PASSWORD=test \
//     -e MARIADB_DATABASE=scamper_test -p 3307:3306 mariadb:11.8.10
//   SCAMPER_TEST_DATABASE_URL='mysql://root:test@127.0.0.1:3307/scamper_test' \
//     npx vitest run test/server/mariadb-stores.test.ts
//
// What these are here for is the scoping. Every store method takes a project's id,
// and a query that forgets it returns somebody else's work -- which the
// in-memory stores cannot catch, because they are a different implementation of
// the same interface rather than the SQL that actually ships.

import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test } from 'vitest'
import type { Pool as SqlPool, RowDataPacket } from 'mysql2/promise'

import { fingerprint } from '../../src/fs/fs'
import { MAX_SNAPSHOTS_ON_SERVER } from '../../src/history/policy'
import {
  MariaDbFileStore,
  MariaDbHistoryStore,
  MariaDbProjects,
} from '../../server/src/mariadb-stores'
import { widenFileContents } from '../../server/src/migrate-projects'
import { DATABASE_URL, emptyDatabase } from './database'

/**
 * A file's contents are bytes (#385). These keep the specs below about the SQL
 * -- scoping, collation, transactions -- rather than about encoding.
 */
const bytes = (contents: string) => new TextEncoder().encode(contents)
const decode = (stored: Uint8Array | undefined) =>
  stored === undefined ? undefined : new TextDecoder().decode(stored)

/** Two projects, so every test can check that neither sees the other's files. */
const ADA = 'project-ada'
const GRACE = 'project-grace'

/** The projects of a whole class. */
const STUDENTS = Array.from({ length: 30 }, (_, n) => `student-${n.toString()}`)

let sql: SqlPool
let files: MariaDbFileStore
let history: MariaDbHistoryStore

describe.skipIf(DATABASE_URL === undefined)('the MariaDB stores', () => {
  beforeAll(async () => {
    // Through connect(), not a bare pool: its `timezone: 'Z'` is part of what
    // makes stored times mean what they say, so a test that configured its own
    // pool would pass while the server shipped a five-hour skew. The CI job
    // runs these under a non-UTC TZ for the same reason.
    sql = await emptyDatabase('stores', [ADA, GRACE, ...STUDENTS])

    files = new MariaDbFileStore(sql)
    history = new MariaDbHistoryStore(sql)
  })

  afterEach(async () => {
    await sql.query('DELETE FROM snapshots')
    await sql.query('DELETE FROM histories')
    await sql.query('DELETE FROM files')
  })

  afterAll(async () => {
    await sql.end()
  })

  describe('projects', () => {
    test('has one Scratch for each account, made when it is first asked for', async () => {
      const projects = new MariaDbProjects(sql)
      const [first, ...others] = await Promise.all(
        Array.from({ length: 8 }, () => projects.scratchOf(`owner of ${ADA}`)))
      expect(new Set(others)).toEqual(new Set([first]))
      expect(await projects.scratchOf(`owner of ${ADA}`)).toBe(first)
      expect(await projects.scratchOf(`owner of ${GRACE}`)).not.toBe(first)
    })

    test('has none for an account that is gone', async () => {
      await expect(new MariaDbProjects(sql).scratchOf('nobody')).rejects.toThrow('foreign key')
    })

    // With INSERT ... SELECT, copies at the same moment waited for each other, and on a
    // new server some of them failed (#904).
    test('are copied without waiting for whoever else uses the file', async () => {
      await files.write(ADA, 'lab.scm', bytes('(+ 1 2)'))
      const [[{ id }]] = await sql.query<RowDataPacket[]>('SELECT id FROM files')
      const other = await sql.getConnection()
      try {
        await other.beginTransaction()
        await other.query('SELECT 1 FROM files WHERE id = ? FOR UPDATE', [id])
        await new MariaDbProjects(sql).addFiles(GRACE, {
          from: ADA,
          files: [{ name: 'lab.scm', as: 'copy.scm', isMoved: false }],
        })
        expect(decode(await files.read(GRACE, 'copy.scm'))).toBe('(+ 1 2)')
      } finally {
        await other.rollback()
        other.release()
      }
    })
  })

  describe('files', () => {
    test('reads back what it wrote', async () => {
      await files.write(ADA, 'hello.scm', bytes('(+ 1 2)'))
      expect(decode(await files.read(ADA, 'hello.scm'))).toBe('(+ 1 2)')
    })

    test('replaces a file in place rather than adding a second row', async () => {
      await files.write(ADA, 'hello.scm', bytes('first'))
      await files.write(ADA, 'hello.scm', bytes('second'))
      expect(decode(await files.read(ADA, 'hello.scm'))).toBe('second')
      expect(await files.list(ADA)).toHaveLength(1)
    })

    test('saves over the text it expects, and nothing else', async () => {
      await files.write(ADA, 'a.scm', bytes('one'))
      expect(await files.write(ADA, 'a.scm', bytes('two'), fingerprint('one'))).toBe(true)
      expect(await files.write(ADA, 'a.scm', bytes('three'), fingerprint('one'))).toBe(false)
      expect(decode(await files.read(ADA, 'a.scm'))).toBe('two')
    })

    test('saves a file that is gone, whatever it expects', async () => {
      expect(await files.write(ADA, 'a.scm', bytes('two'), fingerprint('one'))).toBe(true)
      expect(decode(await files.read(ADA, 'a.scm'))).toBe('two')
    })

    test('lets one of several saves at the same moment through', async () => {
      await files.write(ADA, 'a.scm', bytes('one'))
      const saves = await Promise.all(
        [0, 1, 2, 3, 4, 5, 6, 7].map((n) =>
          files.write(ADA, 'a.scm', bytes(n.toString()), fingerprint('one'))),
      )
      expect(saves.filter((saved) => saved)).toHaveLength(1)
      expect(decode(await files.read(ADA, 'a.scm'))).toBe(saves.indexOf(true).toString())
    })

    // A save that expects something used to lock the row before it made it,
    // and several at once then waited for each other (#901). Each case runs
    // many times, since not every round of them met.
    describe('creating files at the same moment', () => {
      /** Saves a new file for each of `who`, all at once, 20 times over. */
      const createAtOnce = async (who: (round: number) => [string, string][]) => {
        for (let round = 0; round < 20; round++) {
          const saves = await Promise.all(who(round).map(([user, name]) =>
            files.write(user, name, bytes(user + name), fingerprint(''))))
          expect(saves).not.toContain(false)
        }
      }

      test('for one user', async () => {
        await createAtOnce((round) =>
          [0, 1, 2, 3].map((n) => [ADA, `lab${round.toString()}-${n.toString()}.scm`]))
        expect(await files.list(ADA)).toHaveLength(80)
      })

      test('for a class that makes the same file', async () => {
        await createAtOnce((round) =>
          STUDENTS.map((student) => [student, `lab${round.toString()}.scm`]))
        for (const student of STUDENTS) {
          expect(await files.list(student)).toHaveLength(20)
          expect(decode(await files.read(student, 'lab0.scm'))).toBe(`${student}lab0.scm`)
        }
      })

      test('lets one through if it is the same file', async () => {
        for (let round = 0; round < 20; round++) {
          const name = `lab${round.toString()}.scm`
          const saves = await Promise.all([0, 1, 2, 3].map((n) =>
            files.write(ADA, name, bytes(n.toString()), fingerprint(''))))
          expect(saves.filter((saved) => saved)).toHaveLength(1)
          expect(decode(await files.read(ADA, name))).toBe(saves.indexOf(true).toString())
        }
      })
    })

    test('saves as the file is deleted replace it or make it again', async () => {
      for (let round = 0; round < 50; round++) {
        await files.write(ADA, 'a.scm', bytes('one'))
        const [, ...saves] = await Promise.all([
          files.remove(ADA, 'a.scm', new Date()),
          ...['two', 'three', 'four', 'five'].map(async (text) =>
            (await files.write(ADA, 'a.scm', bytes(text), fingerprint('one'))) ? text : null),
        ])
        const saved = saves.filter((text) => text !== null)
        expect(saved).not.toEqual([])
        expect([undefined, ...saved]).toContain(decode(await files.read(ADA, 'a.scm')))
      }
    })

    test('does not save a file whose name is too long', async () => {
      // Rather than say that it did, under a name that was cut short.
      const name = `${'a'.repeat(300)}.scm`
      await expect(files.write(ADA, name, bytes('x'), fingerprint(''))).rejects.toThrow()
      await expect(files.write(ADA, name, bytes('x'))).rejects.toThrow()
      expect(await files.list(ADA)).toEqual([])
    })

    test('keeps one user out of another\'s files', async () => {
      await files.write(ADA, 'hello.scm', bytes('ada'))
      expect(await files.list(GRACE)).toEqual([])
      expect(await files.read(GRACE, 'hello.scm')).toBeUndefined()
    })

    test('will not delete across users', async () => {
      await files.write(ADA, 'hello.scm', bytes('ada'))
      expect(await files.remove(GRACE, 'hello.scm', new Date())).toBe(false)
      expect(decode(await files.read(ADA, 'hello.scm'))).toBe('ada')
    })

    test('will not rename across users', async () => {
      await files.write(ADA, 'hello.scm', bytes('ada'))
      expect(await files.rename(GRACE, 'hello.scm', 'stolen.scm')).toBe(false)
      expect(decode(await files.read(ADA, 'hello.scm'))).toBe('ada')
    })

    test('renaming onto an existing name replaces it, leaving one file', async () => {
      await files.write(ADA, 'from.scm', bytes('moving'))
      await files.write(ADA, 'to.scm', bytes('replaced'))
      expect(await files.rename(ADA, 'from.scm', 'to.scm')).toBe(true)

      const names = (await files.list(ADA)).map((entry) => entry.name)
      expect(names).toEqual(['to.scm'])
      expect(decode(await files.read(ADA, 'to.scm'))).toBe('moving')
    })

    test('renaming a file that is gone leaves the destination alone', async () => {
      // The rename is delete-then-move in a transaction. If the move finds
      // nothing, the delete must not stand: a stale name cache on one machine
      // would otherwise destroy a file another machine had just written.
      await files.write(ADA, 'homework.scm', bytes('weeks of work'))

      expect(await files.rename(ADA, 'ghost.scm', 'homework.scm')).toBe(false)
      expect(decode(await files.read(ADA, 'homework.scm'))).toBe('weeks of work')
    })

    test('a refused cross-user rename leaves the destination alone', async () => {
      await files.write(ADA, 'mine.scm', bytes('ada'))
      await files.write(GRACE, 'target.scm', bytes('grace'))

      expect(await files.rename(GRACE, 'mine.scm', 'target.scm')).toBe(false)
      expect(decode(await files.read(GRACE, 'target.scm'))).toBe('grace')
      expect(decode(await files.read(ADA, 'mine.scm'))).toBe('ada')
    })

    test('names differing only by case are different files', async () => {
      // MariaDB's default collation is case-insensitive, which would fold these
      // into one row -- keeping one file's contents under the other's name.
      // Neither OPFS nor the Node backend behaves that way.
      await files.write(ADA, 'Homework.scm', bytes('capital'))
      await files.write(ADA, 'homework.scm', bytes('lowercase'))

      expect(decode(await files.read(ADA, 'Homework.scm'))).toBe('capital')
      expect(decode(await files.read(ADA, 'homework.scm'))).toBe('lowercase')
      expect(await files.list(ADA)).toHaveLength(2)
    })

    test('names differing only by accent are different files', async () => {
      await files.write(ADA, 'cafe.scm', bytes('plain'))
      await files.write(ADA, 'café.scm', bytes('accented'))

      expect(decode(await files.read(ADA, 'cafe.scm'))).toBe('plain')
      expect(decode(await files.read(ADA, 'café.scm'))).toBe('accented')
    })

    test('lists by name, and previews nothing hidden', async () => {
      await files.write(ADA, 'b.scm', bytes('second'))
      await files.write(ADA, 'a.scm', bytes('first'))
      await files.write(ADA, '.secret', bytes('internal'))

      const listed = await files.list(ADA)
      expect(listed.map((entry) => entry.name)).toEqual([
        '.secret',
        'a.scm',
        'b.scm',
      ])
      expect(listed.find((entry) => entry.name === '.secret')?.preview).toBeNull()
      expect(listed.find((entry) => entry.name === 'a.scm')?.preview).toBe('first')
    })

    test('bytes that are not text survive the column unchanged', async () => {
      // The whole point of LONGBLOB: a PNG signature is not valid UTF-8, and a
      // text column would have rejected or mangled it (#385). The in-memory
      // store cannot catch this -- it is a Map, not a column.
      const png = new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0xff])
      await files.write(ADA, 'cat.png', png)

      expect(await files.read(ADA, 'cat.png')).toEqual(png)
      // And it is listed without a preview rather than read to build one.
      expect((await files.list(ADA))[0].preview).toBeNull()
    })

    test('a long file is previewed without reading all of it', async () => {
      // list() reads only the opening bytes, since it runs on every file
      // switch. The preview is still the first five lines of them.
      await files.write(ADA, 'long.scm', bytes('one\ntwo\nthree\nfour\nfive\nsix\n' + 'x'.repeat(50_000)))

      expect((await files.list(ADA))[0].preview).toBe('one\ntwo\nthree\nfour\nfive')
    })
  })

  // Of databases from before #385. MariaDB has no guarded MODIFY, and a bare one
  // rebuilds the table every time.
  describe('widenFileContents', () => {
    /** @returns the declared type of `files.contents`, lower-cased. */
    async function contentsType(): Promise<string> {
      const [rows] = await sql.query(
        `SELECT DATA_TYPE FROM information_schema.COLUMNS
          WHERE TABLE_SCHEMA = DATABASE()
            AND TABLE_NAME = 'files' AND COLUMN_NAME = 'contents'`,
      )
      return ((rows as { DATA_TYPE: string }[])[0].DATA_TYPE).toLowerCase()
    }

    /** Puts the column back the way a database made before #385 had it. */
    async function makeLegacyTable(): Promise<void> {
      await sql.query('ALTER TABLE files MODIFY contents LONGTEXT NOT NULL')
    }

    test('widens a LONGTEXT column and keeps what was in it', async () => {
      await makeLegacyTable()
      await sql.query(
        `INSERT INTO files (project_id, name, contents, updated_at)
         VALUES (?, ?, ?, NOW(3))`,
        [ADA, 'homework.scm', '(display "λ")'],
      )
      expect(await contentsType()).toBe('longtext')

      await widenFileContents(sql)

      expect(await contentsType()).toBe('longblob')
      // utf8mb4 text to bytes is lossless, multi-byte characters included.
      expect(decode(await files.read(ADA, 'homework.scm'))).toBe('(display "λ")')
    })

    test('is a no-op once the column is already bytes', async () => {
      await makeLegacyTable()
      await widenFileContents(sql)
      await files.write(ADA, 'after.scm', bytes('kept'))

      // A second start must not rewrite the table again.
      await widenFileContents(sql)

      expect(await contentsType()).toBe('longblob')
      expect(decode(await files.read(ADA, 'after.scm'))).toBe('kept')
    })
  })

  describe('history', () => {
    const T1 = new Date('2026-08-01T10:00:00.000Z')
    const T2 = new Date('2026-08-01T11:00:00.000Z')

    test('records a snapshot and indexes it without contents', async () => {
      await history.record(ADA, 'hello.scm', 'first', T1, true)
      const { snapshots } = await history.index(ADA, 'hello.scm')

      expect(snapshots).toHaveLength(1)
      expect(snapshots[0].time).toBe(T1.toISOString())
      // The index carries times and ids only -- the reason snapshots are rows.
      expect(JSON.stringify(snapshots)).not.toContain('first')
    })

    test('names who edited the file, by name, for as long as they have an account', async () => {
      const people = [['id-1', 'Grace'], ['id-2', 'Ada'], ['id-3', 'Linus']]
      for (const person of people) {
        await sql.query('INSERT INTO user (id, name) VALUES (?, ?)', person)
      }
      try {
        await history.record(ADA, 'a.scm', 'one', T1, true)
        await history.record(ADA, 'a.scm', 'two', T2, true, ['id-1', 'id-2', 'gone'])
        await history.record(ADA, 'b.scm', 'other', T2, true, ['id-3'])
        const authors = async () =>
          (await history.index(ADA, 'a.scm')).snapshots.map((snapshot) => snapshot.authors)
        expect(await authors())
          .toEqual([[{ id: 'id-2', name: 'Ada' }, { id: 'id-1', name: 'Grace' }], []])

        await sql.query("DELETE FROM user WHERE id = 'id-1'")
        expect(await authors()).toEqual([[{ id: 'id-2', name: 'Ada' }], []])
      } finally {
        await sql.query("DELETE FROM user WHERE id LIKE 'id-%'")
      }
    })

    test('gives back the time it was given, not the server\'s local reading', async () => {
      // DATETIME carries no zone. Without `timezone: 'Z'` on the pool this
      // comes back shifted by the server's offset -- and a head timestamp in
      // the future makes addsNothing suppress every later snapshot.
      await history.record(ADA, 'hello.scm', 'first', T1, true)
      const { snapshots } = await history.index(ADA, 'hello.scm')
      expect(snapshots[0].time).toBe('2026-08-01T10:00:00.000Z')
    })

    test('orders newest first', async () => {
      await history.record(ADA, 'hello.scm', 'first', T1, true)
      await history.record(ADA, 'hello.scm', 'second', T2, true)

      const { snapshots } = await history.index(ADA, 'hello.scm')
      expect(snapshots.map((s) => s.time)).toEqual([
        T2.toISOString(),
        T1.toISOString(),
      ])
    })

    test('skips a save that adds nothing', async () => {
      await history.record(ADA, 'hello.scm', 'same', T1, true)
      const again = await history.record(ADA, 'hello.scm', 'same', T2, true)

      expect(again.recorded).toBe(false)
      expect((await history.index(ADA, 'hello.scm')).snapshots).toHaveLength(1)
    })

    // Up to 4.11.0 a file had 50 at most.
    test('goes on from 50 versions to the limit, and then drops the oldest', async () => {
      const record = (n: number) => history.record(
        ADA, 'a.scm', `edit ${n.toString()}`, new Date(T1.getTime() + n * 60_000), true)
      const kept = async () => {
        const { snapshots } = await history.index(ADA, 'a.scm')
        const oldest = snapshots[snapshots.length - 1]
        return [snapshots.length, await history.read(ADA, 'a.scm', oldest.id)]
      }
      await history.record(ADA, 'b.scm', 'older, but another file', T1, true)
      for (let n = 1; n <= 50; n++) await record(n)
      const { recorded, head } = await record(51)
      expect([recorded, head?.contents]).toEqual([true, 'edit 51'])
      expect(await kept()).toEqual([51, 'edit 1'])

      for (let n = 52; n <= MAX_SNAPSHOTS_ON_SERVER; n++) await record(n)
      expect(await kept()).toEqual([MAX_SNAPSHOTS_ON_SERVER, 'edit 1'])
      await record(MAX_SNAPSHOTS_ON_SERVER + 1)
      expect(await kept()).toEqual([MAX_SNAPSHOTS_ON_SERVER, 'edit 2'])
      expect((await history.index(ADA, 'b.scm')).snapshots).toHaveLength(1)
    })

    test('says whether a version has exactly these contents', async () => {
      await history.record(ADA, 'a.scm', '(define é 1)', T1, true)
      await history.record(ADA, 'a.scm', 'two', T2, true)

      expect(await history.has(ADA, 'a.scm', '(define é 1)')).toBe(true)
      for (const other of ['(define e 1)', '(Define é 1)', '(define é 1) ']) {
        expect(await history.has(ADA, 'a.scm', other)).toBe(false)
      }
      expect(await history.has(ADA, 'b.scm', 'two')).toBe(false)
      expect(await history.has(GRACE, 'a.scm', 'two')).toBe(false)
    })

    test('keeps one user out of another\'s history', async () => {
      await history.record(ADA, 'hello.scm', 'ada', T1, true)

      expect(await history.list(GRACE)).toEqual([])
      expect((await history.index(GRACE, 'hello.scm')).snapshots).toEqual([])
    })

    test('refuses a snapshot id guessed from another user\'s history', async () => {
      await history.record(ADA, 'hello.scm', 'ada', T1, true)
      const { snapshots } = await history.index(ADA, 'hello.scm')

      // Ids are sequential, so they are guessable by design; what stops a guess
      // is that reading one is scoped to the asking user's history.
      expect(await history.read(GRACE, 'hello.scm', snapshots[0].id)).toBeNull()
      expect(await history.read(ADA, 'hello.scm', snapshots[0].id)).toBe('ada')
    })

    test('renaming a file with no history keeps the destination\'s', async () => {
      // A file saved a minute ago has no snapshot yet (the merge window), so
      // renaming it onto a name carrying weeks of history must not take that
      // history with it -- which is the recovery path #42 exists for.
      await history.record(ADA, 'keeper.scm', 'weeks of versions', T1, true)
      await files.write(ADA, 'brand-new.scm', bytes('x'))
      await files.rename(ADA, 'brand-new.scm', 'keeper.scm')
      expect((await history.index(ADA, 'keeper.scm')).snapshots).toHaveLength(1)

      // Nor if one was begun, and its first version could not be added.
      await files.write(ADA, 'brand-new.scm', bytes('x'))
      await sql.query(
        'INSERT INTO histories (project_id, filename) VALUES (?, ?)', [ADA, 'brand-new.scm'])
      await files.rename(ADA, 'brand-new.scm', 'keeper.scm')
      expect((await history.index(ADA, 'keeper.scm')).snapshots).toHaveLength(1)
    })

    test('marks a deletion and clears it on the next record', async () => {
      await files.write(ADA, 'hello.scm', bytes('ada'))
      await history.record(ADA, 'hello.scm', 'ada', T1, true)
      await files.remove(ADA, 'hello.scm', T2)
      expect((await history.list(ADA))[0].deletedAt).toBe(T2.toISOString())

      await history.record(ADA, 'hello.scm', 'back', T2, true)
      expect((await history.list(ADA))[0].deletedAt).toBeUndefined()
    })

    describe('goes with its file', () => {
      const contentsOf = async (filename: string) => {
        const { snapshots } = await history.index(ADA, filename)
        return Promise.all(snapshots.map(({ id }) => history.read(ADA, filename, id)))
      }

      beforeEach(async () => {
        await files.write(ADA, 'a.scm', bytes('moving'))
        await history.record(ADA, 'a.scm', 'moving', T1, true)
      })

      test('when that is renamed', async () => {
        await files.write(ADA, 'b.scm', bytes('replaced'))
        await history.record(ADA, 'b.scm', 'replaced', T1, true)
        await files.rename(ADA, 'a.scm', 'b.scm')
        expect(await contentsOf('b.scm')).toEqual(['moving'])
        expect(await contentsOf('a.scm')).toEqual([])
      })

      test('when that is deleted, but stays readable', async () => {
        await files.remove(ADA, 'a.scm', T2)
        expect(await history.list(ADA)).toEqual([
          { filename: 'a.scm', deletedAt: T2.toISOString() },
        ])
        expect(await contentsOf('a.scm')).toEqual(['moving'])
      })

      test('not if there is no such file', async () => {
        await files.remove(ADA, 'a.scm', T2)
        expect(await files.rename(ADA, 'a.scm', 'b.scm')).toBe(false)
        expect(await files.remove(ADA, 'a.scm', new Date())).toBe(false)
        expect(await history.list(ADA)).toEqual([
          { filename: 'a.scm', deletedAt: T2.toISOString() },
        ])
      })

      // To MariaDB these are the same name.
      test('and stays when only a space is taken off the end of a name', async () => {
        await files.rename(ADA, 'a.scm ', 'a.scm')
        expect(await contentsOf('a.scm')).toEqual(['moving'])
      })

      test('or neither changes', async () => {
        // The connection breaks at the first change to a history.
        const breaking = {
          getConnection: async () => {
            const connection = await sql.getConnection()
            return {
              beginTransaction: () => connection.beginTransaction(),
              commit: () => connection.commit(),
              rollback: () => connection.rollback(),
              release: () => { connection.release() },
              query: (statement: string, values: unknown[]) => {
                if (/^(UPDATE|DELETE FROM) histories/.test(statement)) {
                  throw new Error('connection lost')
                }
                return connection.query(statement, values)
              },
            }
          },
        } as unknown as SqlPool
        const broken = new MariaDbFileStore(breaking)
        await expect(broken.rename(ADA, 'a.scm', 'b.scm')).rejects.toThrow('connection lost')
        await expect(broken.remove(ADA, 'a.scm', T2)).rejects.toThrow('connection lost')
        expect(decode(await files.read(ADA, 'a.scm'))).toBe('moving')
        expect(await files.list(ADA)).toHaveLength(1)
      })
    })

    describe('at the same moment', () => {
      test('several versions are each recorded once', async () => {
        await history.record(ADA, 'a.scm', 'start', T1, true)
        await Promise.all([0, 1, 2, 3, 4, 5, 6, 7].map((n) =>
          history.record(ADA, 'a.scm', (n % 2).toString().repeat(n + 1), T2, true)))
        expect((await history.index(ADA, 'a.scm')).snapshots).toHaveLength(9)
      })

      test('the same version is recorded once', async () => {
        for (let round = 0; round < 20; round++) {
          const name = `lab${round.toString()}.scm`
          const outcomes = await Promise.all([0, 1, 2, 3].map(() =>
            history.record(ADA, name, 'same', T1, true)))
          expect(outcomes.filter(({ recorded }) => recorded)).toHaveLength(1)
          expect((await history.index(ADA, name)).snapshots).toHaveLength(1)
        }
      })

      test('a whole class records its first version', async () => {
        for (let round = 0; round < 10; round++) {
          await Promise.all(STUDENTS.map((student) =>
            history.record(student, `lab${round.toString()}.scm`, student, T1, true)))
        }
        for (const student of STUDENTS) {
          expect(await history.list(student)).toHaveLength(10)
        }
      })

      test('a version is recorded as another file takes the name', async () => {
        for (let round = 0; round < 50; round++) {
          await files.write(ADA, 'a.scm', bytes('a'))
          await history.record(ADA, 'a.scm', 'a', T1, true)
          await history.record(ADA, 'b.scm', 'b', T1, true)
          const [renamed, { recorded }] = await Promise.all([
            files.rename(ADA, 'a.scm', 'b.scm'),
            history.record(ADA, 'b.scm', `b${round.toString()}`, T2, true),
          ])
          expect([renamed, recorded]).toEqual([true, true])
          expect((await history.list(ADA)).map(({ filename }) => filename)).toEqual(['b.scm'])
          await sql.query('DELETE FROM histories')
        }
      })

      // As above, at the one point where it makes a difference.
      test('a version is recorded although its history has just gone', async () => {
        await history.record(ADA, 'a.scm', 'before', T1, true)
        let isGone = false
        const pool = {
          query: (statement: string, values: unknown[]) => sql.query(statement, values),
          getConnection: async () => {
            if (!isGone) await sql.query('DELETE FROM histories')
            isGone = true
            return sql.getConnection()
          },
        } as unknown as SqlPool
        const outcome = await new MariaDbHistoryStore(pool).record(ADA, 'a.scm', 'after', T2, true)
        expect(outcome.recorded).toBe(true)
        expect((await history.index(ADA, 'a.scm')).snapshots).toHaveLength(1)
      })

      test('two files swap names, or one replaces the other', async () => {
        for (let round = 0; round < 50; round++) {
          for (const name of ['a.scm', 'b.scm']) {
            await files.write(ADA, name, bytes(name))
            await history.record(ADA, name, name, T1, true)
          }
          await Promise.all([
            files.rename(ADA, 'a.scm', 'b.scm'),
            files.rename(ADA, 'b.scm', 'a.scm'),
          ])
          const left = await files.list(ADA)
          expect(left).toHaveLength(1)
          const [{ name }] = left
          const { snapshots } = await history.index(ADA, name)
          expect(await history.read(ADA, name, snapshots[0].id))
            .toBe(decode(await files.read(ADA, name)))
          await sql.query('DELETE FROM histories')
        }
      })
    })

    test('leaves no tombstone for a file that had no history', async () => {
      await files.write(ADA, 'never-saved.scm', bytes('x'))
      await files.remove(ADA, 'never-saved.scm', T1)
      expect(await history.list(ADA)).toEqual([])
    })

    test('keeps no history of the IDE\'s own files', async () => {
      const outcome = await history.record(ADA, '.scamper.config', '{}', T1, true)
      expect(outcome.recorded).toBe(false)
      expect(await history.list(ADA)).toEqual([])
    })
  })
})
