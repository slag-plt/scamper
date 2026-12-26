// @vitest-environment node

// Labs (#904), against a real MariaDB, and skipped without one: see
// mariadb-stores.test.ts.

import type { ResultSetHeader, RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'
import { afterAll, beforeAll, beforeEach, describe, expect, test } from 'vitest'

import { giveUpProjects } from '../../server/src/mariadb-stores'
import { DATABASE_URL, emptyDatabase } from './database'

let sql: SqlPool

/** Each has a project of that name, and an account called `owner of` it. */
const PROJECTS = ['starter', 'ada', 'ben', 'cleo']

const run = async (statement: string, ...values: unknown[]) =>
  (await sql.query<ResultSetHeader>(statement, values))[0]

const startFrom = (lab: string, project: string, by = project) =>
  run('INSERT INTO lab_projects (project_id, lab_id, started_by, started_at) VALUES (?, ?, ?, NOW(3))',
    project, lab, `owner of ${by}`)

/** @returns the first column of what a query finds */
async function ask(query: string): Promise<unknown[]> {
  const [rows] = await sql.query<RowDataPacket[]>(query)
  return rows.map((row) => Object.values(row)[0] as unknown)
}

describe.skipIf(DATABASE_URL === undefined)('the tables of labs', () => {
  beforeAll(async () => {
    sql = await emptyDatabase('labs', [])
  })

  beforeEach(async () => {
    await run('DELETE FROM projects')
    await run('DELETE FROM user')
    for (const id of PROJECTS) {
      await run('INSERT INTO user (id) VALUES (?)', `owner of ${id}`)
      await run('INSERT INTO projects (id, owner_id, name, created_at) VALUES (?, ?, ?, NOW(3))',
        id, `owner of ${id}`, id)
    }
    await run('INSERT INTO user (id) VALUES ("hart"), ("sam")')
    await run('INSERT INTO instructors (user_id) VALUES ("hart"), ("sam")')
    for (const id of ['lab 1', 'lab 2']) {
      await run(`INSERT INTO labs (id, owner_id, name, starter_id, has_starter, token, created_at)
                 VALUES (?, "hart", "Lab", "starter", TRUE, ?, NOW(3))`, id, `link to ${id}`)
      await run('INSERT INTO lab_staff (lab_id, user_id, joined_at) VALUES (?, "sam", NOW(3))', id)
    }
    await startFrom('lab 1', 'ada')
    await startFrom('lab 1', 'ben')
  })

  afterAll(async () => {
    await sql.end()
  })

  test('hold one project for each student and lab, and one lab for each project', async () => {
    await expect(startFrom('lab 1', 'cleo', 'ada')).rejects.toThrow('uniq_lab_start')
    await expect(startFrom('lab 2', 'ada')).rejects.toThrow('PRIMARY')
    await startFrom('lab 2', 'cleo', 'ada')
    expect(await ask('SELECT project_id FROM lab_projects ORDER BY 1')).toEqual(['ada', 'ben', 'cleo'])
  })

  test('hold a link for one lab only, and any number of labs without one', async () => {
    await expect(run('UPDATE labs SET token = "the same"')).rejects.toThrow('uniq_lab_token')
    expect(await ask('SELECT id FROM labs WHERE token = "Link to lab 1"')).toEqual([])
    await run('UPDATE labs SET token = NULL')
  })

  // An older server deletes projects and accounts without knowing of these tables.
  test('let go of a starter that is deleted', async () => {
    await run('DELETE FROM projects WHERE id = "starter"')
    expect(await ask('SELECT has_starter FROM labs WHERE starter_id IS NULL')).toEqual([1, 1])
  })

  test('forget a project that is deleted', async () => {
    await run('DELETE FROM projects WHERE id = "ada"')
    expect(await ask('SELECT project_id FROM lab_projects')).toEqual(['ben'])
  })

  test('keep a project for the partner of a student whose account is deleted', async () => {
    await run(`INSERT INTO project_members (project_id, user_id, access, joined_at)
               VALUES ("ada", "owner of cleo", "edit", NOW(3))`)
    for (const id of ['owner of ada', 'owner of ben']) {
      await giveUpProjects(sql, id)
      await run('DELETE FROM user WHERE id = ?', id)
    }
    expect(await ask('SELECT project_id FROM lab_projects')).toEqual(['ada'])
    expect(await ask('SELECT started_by FROM lab_projects')).toEqual([null])
    // Who can still start a project of their own.
    await startFrom('lab 1', 'cleo')
  })

  test.each([
    ['is deleted', 'DELETE FROM labs WHERE id = "lab 1"', ['lab 2']],
    ['loses its owner', 'DELETE FROM user WHERE id = "hart"', []],
  ])('leave the students their projects if a lab %s', async (_, statement, left) => {
    await run(statement)
    expect(await ask('SELECT id FROM labs')).toEqual(left)
    expect(await ask('SELECT lab_id FROM lab_staff')).toEqual(left)
    expect(await ask('SELECT project_id FROM lab_projects')).toEqual([])
    expect(await ask('SELECT id FROM projects ORDER BY id')).toEqual([...PROJECTS].sort())
  })

  test('let go of an assistant whose account is deleted', async () => {
    await run('DELETE FROM user WHERE id = "sam"')
    expect(await ask('SELECT user_id FROM instructors')).toEqual(['hart'])
    expect(await ask('SELECT user_id FROM lab_staff')).toEqual([])
    expect(await ask('SELECT id FROM labs ORDER BY id')).toEqual(['lab 1', 'lab 2'])
  })

  test('keep the labs of someone who is no instructor any more', async () => {
    await run('DELETE FROM instructors WHERE user_id = "hart"')
    expect(await ask('SELECT id FROM labs ORDER BY id')).toEqual(['lab 1', 'lab 2'])
  })
})
