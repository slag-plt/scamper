// Version 2 of the database: every file and history moves out of its account and into a
// project of that account, called Scratch (#903).

import type { RowDataPacket } from 'mysql2/promise'

import type { Step } from './migrations'
import { numberFrom, type Sql } from './sql'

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

const PROJECT_ID = 'CHAR(36) COLLATE utf8mb4_nopad_bin'

/** What files are in. schema.sql explains it, and makes it in a new database. */
const PROJECTS = `
  CREATE TABLE IF NOT EXISTS projects (
    id         ${PROJECT_ID} PRIMARY KEY,
    owner_id   VARCHAR(36)  NOT NULL,
    name       VARCHAR(255) NOT NULL,
    scratch_of VARCHAR(36)  NULL,
    created_at DATETIME(3)  NOT NULL,
    UNIQUE KEY uniq_scratch (scratch_of),
    KEY idx_owner (owner_id),
    CONSTRAINT chk_scratch CHECK (scratch_of IS NULL OR scratch_of = owner_id),
    CONSTRAINT fk_project_owner FOREIGN KEY (owner_id) REFERENCES user (id)
      ON DELETE RESTRICT
  )`

/** How often to take in rows that an older server keeps adding. */
const MAX_TRIES = 4

export const filesToProjects: Step = {
  async prepare(sql) {
    await widenFileContents(sql)
    await sql.query(PROJECTS)
    await addScratchProjects(sql)
    const tables = await tablesByAccount(sql)
    if (tables.length > 0) console.log('Moving files into projects (#903)...')
    for (const { table } of tables) {
      await sql.query(
        `ALTER TABLE ${table} ADD COLUMN IF NOT EXISTS project_id ${PROJECT_ID} NULL AFTER id`)
      await putIntoScratch(sql, table)
    }
    for (const { table } of tables) await checkOwners(sql, table)
  },

  async change(sql) {
    for (const { table, name, old, new: now } of await tablesByAccount(sql)) {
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
    await dropFileSharing(sql)
  },
}

/**
 * Makes `files.contents` bytes if it is still text, as before #385. Converting utf8mb4
 * text to bytes loses nothing.
 */
export async function widenFileContents(sql: Sql): Promise<void> {
  const [columns] = await sql.query<RowDataPacket[]>(
    `SELECT 1 FROM information_schema.COLUMNS
      WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'files'
        AND COLUMN_NAME = 'contents' AND DATA_TYPE = 'longtext'`)
  if (columns.length === 0) return
  console.log('Migrating files.contents from LONGTEXT to LONGBLOB (#385)...')
  await sql.query('ALTER TABLE files MODIFY contents LONGBLOB NOT NULL')
}

/** Gives a Scratch project to each account that has none. */
async function addScratchProjects(sql: Sql): Promise<void> {
  await sql.query(
    `INSERT INTO projects (id, owner_id, name, scratch_of, created_at)
     SELECT UUID_v4(), user.id, 'Scratch', user.id, UTC_TIMESTAMP(3) FROM user
      WHERE NOT EXISTS (SELECT 1 FROM projects WHERE scratch_of = user.id)`)
}

/** @returns those of the tables whose rows still belong to accounts */
async function tablesByAccount(sql: Sql): Promise<typeof TABLES> {
  const left: typeof TABLES = []
  for (const each of TABLES) if (await isByAccount(sql, each.table)) left.push(each)
  return left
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
