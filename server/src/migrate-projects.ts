// Moves every file and history out of its account and into a project of that account,
// called Scratch (#903). Once: on a database that has been moved, it finds nothing to do.
//
// It can stop anywhere, even with the database killed, and goes on with the next run.
// Until the last statement for `files`, a server from before can still use the tables,
// so a move that fails there takes nothing from anyone.

import type { Connection, RowDataPacket } from 'mysql2/promise'

type Sql = Pick<Connection, 'query'>

/** The tables to move, `files` first: it is the one that the disk may be too full for. */
const TABLES = [
  {
    table: 'files',
    name: 'name',
    old: { key: 'uniq_user_name', reference: 'fk_file_user' },
    new: { key: 'uniq_project_name', reference: 'fk_file_project' },
  },
  {
    table: 'histories',
    name: 'filename',
    old: { key: 'uniq_user_file', reference: 'fk_hist_user' },
    new: { key: 'uniq_project_file', reference: 'fk_hist_project' },
  },
]

/** As in schema.sql. */
const PROJECT_ID = 'CHAR(36) COLLATE utf8mb4_nopad_bin'

/** How often to take in rows that an older server keeps adding. */
const MAX_TRIES = 4

/** How long to wait for another migration, such as that of a server starting beside it. */
const LOCK_SECONDS = 10

/** @param sql one connection and not a pool, since the lock belongs to a connection */
export async function migrateToProjects(sql: Sql): Promise<void> {
  // The lock is of the whole MariaDB, which can have several databases.
  const lock = "CONCAT('scamper-migration ', DATABASE())"
  if (await numberFrom(sql, `SELECT GET_LOCK(${lock}, ${LOCK_SECONDS})`) !== 1) {
    throw new Error('Another migration of this database is running.')
  }
  try {
    await addScratchProjects(sql)
    await moveTables(sql)
    await dropFileSharing(sql)
  } finally {
    // Which a broken connection has done already. What broke it is worth more to know.
    await sql.query(`SELECT RELEASE_LOCK(${lock})`).catch(() => undefined)
  }
}

/** Gives a Scratch project to each account that has none. */
async function addScratchProjects(sql: Sql): Promise<void> {
  await sql.query(
    `INSERT INTO projects (id, owner_id, name, scratch_of, created_at)
     SELECT UUID_v4(), user.id, 'Scratch', user.id, UTC_TIMESTAMP(3) FROM user
      WHERE NOT EXISTS (SELECT 1 FROM projects WHERE scratch_of = user.id)`)
}

async function moveTables(sql: Sql): Promise<void> {
  const left: typeof TABLES = []
  for (const each of TABLES) if (await isByAccount(sql, each.table)) left.push(each)
  if (left.length === 0) return
  console.log('Moving files into projects (#903)...')

  for (const { table } of left) {
    await sql.query(
      `ALTER TABLE ${table} ADD COLUMN IF NOT EXISTS project_id ${PROJECT_ID} NULL AFTER id`)
    await putIntoScratch(sql, table)
  }

  // All of them before the first is changed for good.
  for (const { table } of left) await checkOwners(sql, table)

  for (const { table, name, old, new: now } of left) {
    // One statement, so that it happens as a whole or not at all. It fails if a row
    // without a project was added since the check.
    await sql.query(
      `ALTER TABLE ${table}
         MODIFY project_id ${PROJECT_ID} NOT NULL,
         ADD UNIQUE KEY ${now.key} (project_id, ${name}),
         ADD CONSTRAINT ${now.reference} FOREIGN KEY (project_id) REFERENCES projects (id)
           ON DELETE CASCADE,
         DROP FOREIGN KEY ${old.reference},
         DROP KEY ${old.key},
         DROP COLUMN user_id`)
  }
  console.log('Every file is in a project now.')
}

/** @returns true if the rows of `table` still belong to accounts, false if to projects */
async function isByAccount(sql: Sql, table: string): Promise<boolean> {
  const isNullable = await columnsOf(sql, table)
  const [user, project] = [isNullable.get('user_id'), isNullable.get('project_id')]
  if (user === false && project !== false) return true
  if (user === undefined && project === false) return false
  throw new Error(`The table ${table} is neither as before projects nor as after.`)
}

/** Puts the rows that are in no project yet into the Scratch project of their account. */
async function putIntoScratch(sql: Sql, table: string): Promise<void> {
  await sql.query(
    `UPDATE ${table} JOIN projects ON projects.scratch_of = ${table}.user_id
        SET ${table}.project_id = projects.id WHERE ${table}.project_id IS NULL`)
}

/** @throws unless each row of `table` is in the Scratch project of its own account */
async function checkOwners(sql: Sql, table: string): Promise<void> {
  for (let tries = 1; ; tries++) {
    const misplaced = await numberFrom(sql,
      `SELECT COUNT(*) FROM ${table} LEFT JOIN projects ON projects.id = project_id
        WHERE NOT (scratch_of <=> user_id)`)
    if (misplaced === 0) return
    if (tries === MAX_TRIES) {
      throw new Error(`${misplaced} rows of ${table} are not in the project of their account.`)
    }
    // Saved by an older server just now, maybe for an account that is new too.
    await addScratchProjects(sql)
    await putIntoScratch(sql, table)
  }
}

/** Drops the tables of the sharing of single files, which was never released. */
async function dropFileSharing(sql: Sql): Promise<void> {
  for (const table of ['file_members', 'file_links']) {
    if ((await columnsOf(sql, table)).size === 0) continue
    const rows = await numberFrom(sql, `SELECT COUNT(*) FROM ${table}`)
    console.log(`Dropping ${table} (rows: ${rows}), since projects are shared now.`)
    await sql.query(`DROP TABLE ${table}`)
  }
}

/** @returns whether each column of `table` may be null, and nothing if there is no such table */
async function columnsOf(sql: Sql, table: string): Promise<Map<string, boolean>> {
  const [columns] = await sql.query<RowDataPacket[]>(
    `SELECT COLUMN_NAME AS name, IS_NULLABLE AS isNullable FROM information_schema.COLUMNS
      WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = ?`,
    [table])
  return new Map(columns.map(({ name, isNullable }) =>
    [name as string, isNullable === 'YES']))
}

/** @returns the one number that `query` answers */
async function numberFrom(sql: Sql, query: string): Promise<number> {
  const [rows] = await sql.query<RowDataPacket[]>(query)
  return Number(Object.values(rows[0])[0])
}
