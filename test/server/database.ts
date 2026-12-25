import type { Pool as SqlPool } from 'mysql2/promise'

import { applySchema, connect } from '../../server/src/db'

/** The MariaDB for tests, or undefined to skip those: see mariadb-stores.test.ts. */
export const DATABASE_URL = process.env.SCAMPER_TEST_DATABASE_URL

/**
 * @param name of the test file, which gets a database of its own, since others run
 *        at the same time
 * @param users the ids of its accounts
 * @returns a connection to an empty database with the tables that the server makes
 */
export async function emptyDatabase(name: string, users: string[]): Promise<SqlPool> {
  const url = new URL(DATABASE_URL ?? '')
  const database = `${url.pathname.slice(1)}_${name}`

  const { sql } = connect(url.href)
  await sql.query(`DROP DATABASE IF EXISTS ${database}`)
  await sql.query(`CREATE DATABASE ${database}`)
  // BetterAuth's, which ours refer to.
  await sql.query(`CREATE TABLE ${database}.user (id VARCHAR(36) PRIMARY KEY)`)
  for (const id of users) await sql.query(`INSERT INTO ${database}.user VALUES (?)`, [id])
  await sql.end()

  url.pathname = database
  await applySchema(url.href)
  return connect(url.href).sql
}
