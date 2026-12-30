// Brings a database to the version of the tables in schema.sql. It says which one it has
// in its table `schema_versions`, and one without that is of version 1.
//
// How to change a table is in docs/server.md, "Changing the tables".

import type { RowDataPacket } from 'mysql2/promise'

import { filesToProjects } from './migrate-projects'
import { storedSizes } from './migrate-sizes'
import { numberFrom, type Sql } from './sql'

/**
 * How a database gets from the version before to the next one. It finds the tables as the
 * version before left them, so a later version does not have to change this one.
 *
 * If it is cut off anywhere, even with the database killed, both parts are run again from
 * the start. So each does only what is left to do.
 */
export interface Step {
  /** All that a server of the version before can still live with. */
  prepare(sql: Sql): Promise<void>
  /** The rest. From here on, only the next version can use the database. */
  change(sql: Sql): Promise<void>
}

/** By the version that each leads to. */
const STEPS: Partial<Record<number, Step>> = {
  2: filesToProjects,
  3: storedSizes,
}

/** How long to wait for another migration, such as that of a server starting beside it. */
const LOCK_SECONDS = 10

/** @returns the version that `schema`, the text of schema.sql, says it is */
export const versionIn = (schema: string): number =>
  Number(/^-- Version (\d+)$/m.exec(schema)?.[1] ?? 1)

/**
 * Upgrades the database to the version of `schema`, the text of schema.sql, one step after
 * the other, and then makes the tables that are absent. A new database needs no steps.
 */
export async function migrate(sql: Sql, schema: string, steps = STEPS): Promise<void> {
  // The lock is of the whole MariaDB, which can have several databases.
  const lock = "CONCAT('scamper-migration ', DATABASE())"
  if (await numberFrom(sql, `SELECT GET_LOCK(${lock}, ${LOCK_SECONDS})`) !== 1) {
    throw new Error('Another migration of this database is running.')
  }
  try {
    const newest = versionIn(schema)
    const { version, isFinished } = await versionOf(sql)
    if (version > newest) {
      throw new Error(
        `The database is of version ${version}, and this server only knows version ` +
          `${newest}. A newer version of Scamper has used it.`)
    }
    if (version === 0) {
      // Before there is any table, or it would look like an old database if this is cut off.
      await note(sql, newest)
      await finish(sql, newest)
    } else {
      for (let next = isFinished ? version + 1 : version; next <= newest; next++) {
        const step = steps[next]
        if (step === undefined) throw new Error(`There is no step to version ${next}.`)
        await step.prepare(sql)
        // Before the change and not after it: as long as the database says that it is of
        // the version before, a server of that version may be started again.
        await note(sql, next)
        await step.change(sql)
        await finish(sql, next)
      }
    }
    await sql.query(schema)
  } finally {
    // Which a broken connection has done already. What broke it is worth more to know.
    await sql.query(`SELECT RELEASE_LOCK(${lock})`).catch(() => undefined)
  }
}

/**
 * @returns the version of the database, or 0 if it is new, and whether the upgrade to it
 *          is finished. The scripts in scripts/server/ find it out in the same way.
 */
export async function versionOf(sql: Sql): Promise<{ version: number; isFinished: boolean }> {
  await sql.query(
    `CREATE TABLE IF NOT EXISTS schema_versions (
       version     INT UNSIGNED PRIMARY KEY,
       begun_at    DATETIME(3) NOT NULL,
       finished_at DATETIME(3) NULL
     )`)
  const [versions] = await sql.query<RowDataPacket[]>(
    'SELECT version, finished_at FROM schema_versions ORDER BY version DESC LIMIT 1')
  const newest = versions.at(0)
  if (newest !== undefined) {
    return { version: newest.version as number, isFinished: newest.finished_at !== null }
  }
  const [files] = await sql.query<RowDataPacket[]>('SHOW TABLES LIKE \'files\'')
  return { version: files.length > 0 ? 1 : 0, isFinished: true }
}

/** Notes that the database is of `version` from now on, if only half way. */
async function note(sql: Sql, version: number): Promise<void> {
  await sql.query(
    `INSERT IGNORE INTO schema_versions (version, begun_at)
     VALUES (${version}, UTC_TIMESTAMP(3))`)
}

async function finish(sql: Sql, version: number): Promise<void> {
  await sql.query(
    `UPDATE schema_versions SET finished_at = UTC_TIMESTAMP(3) WHERE version = ${version}`)
}
