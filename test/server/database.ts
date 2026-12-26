import { createConnection } from 'mysql2/promise'
import type { Pool as SqlPool } from 'mysql2/promise'

import { applySchema, connect } from '../../server/src/db'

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
 * @param users the ids of its accounts
 * @returns a connection to an empty database with the tables that the server makes
 */
export async function emptyDatabase(name: string, users: string[]): Promise<SqlPool> {
  const url = await makeDatabase(name,
    // BetterAuth's, which ours refer to.
    `CREATE TABLE user (id VARCHAR(36) PRIMARY KEY, name VARCHAR(255) NOT NULL);
     ${users.map((id) => `INSERT INTO user VALUES ('${id}', '${id}');`).join('')}`)
  await applySchema(url)
  return connect(url).sql
}
