import { createConnection } from 'mysql2/promise'
import type { Pool as SqlPool } from 'mysql2/promise'

import { applySchema, connect } from '../../server/src/db'
import { mariaDbStores } from '../../server/src/mariadb-stores'
import type { Stores } from '../../server/src/stores'
import { memoryAuth } from './memory-auth'

/** The MariaDB for tests, or undefined to skip those: see mariadb-stores.test.ts. */
export const DATABASE_URL = process.env.SCAMPER_TEST_DATABASE_URL

/**
 * Makes a database, in place of the last one with that name.
 * @param name of the test file, which gets a database of its own, since others run
 *        at the same time
 * @param statements what to fill it with
 * @returns the URL of it
 */
export async function makeDatabase(name: string, statements: string): Promise<string> {
  const url = new URL(DATABASE_URL ?? '')
  const database = `${url.pathname.slice(1)}_${name}`
  const sql = await createConnection({ uri: url.href, multipleStatements: true })
  await sql.query(
    `DROP DATABASE IF EXISTS ${database}; CREATE DATABASE ${database}; USE ${database};`)
  await sql.query(statements)
  await sql.end()
  url.pathname = database
  return url.href
}

/**
 * @param name as for {@link makeDatabase}
 * @param projects the ids of its projects, each of an account of its own
 * @returns a connection to a database with the tables that the server makes, and no files
 */
export async function emptyDatabase(name: string, projects: string[]): Promise<SqlPool> {
  // BetterAuth's, which ours refer to.
  const url = await makeDatabase(
    name, 'CREATE TABLE user (id VARCHAR(36) PRIMARY KEY, name TEXT, email VARCHAR(255))')
  await applySchema(url)
  const { sql } = connect(url)
  for (const id of projects) {
    await sql.query('INSERT INTO user (id) VALUES (?)', [`owner of ${id}`])
    await sql.query(
      'INSERT INTO projects (id, owner_id, name, created_at) VALUES (?, ?, \'Test\', NOW())',
      [id, `owner of ${id}`])
  }
  return sql
}

/** @returns the server's stores in that database, except for changing accounts */
export const storesIn = (sql: SqlPool): Stores => mariaDbStores(sql, memoryAuth().auth)
