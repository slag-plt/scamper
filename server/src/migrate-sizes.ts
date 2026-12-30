// Version 3 of the database: it works out by itself how large each file and version is, how
// a file begins, and the checksum of a version (#984, #988, #989). Before, that took reading
// all of their contents each time.

import type { Step } from './migrations'

export const storedSizes: Step = {
  // The older server can live with this, as it names the columns that it writes.
  async prepare(sql) {
    console.log('Working out the size of every file and version (#989)...')
    await sql.query(
      `ALTER TABLE files
         ADD COLUMN IF NOT EXISTS preview VARBINARY(1000) AS (LEFT(contents, 1000)) STORED,
         ADD COLUMN IF NOT EXISTS size INT UNSIGNED AS (OCTET_LENGTH(contents)) STORED,
         ADD KEY IF NOT EXISTS idx_file_size (project_id, size)`)
    // There is none yet if the database was of version 1 just now.
    await sql.query(
      `ALTER TABLE IF EXISTS documents
         ADD COLUMN IF NOT EXISTS size INT UNSIGNED AS (OCTET_LENGTH(state)) STORED,
         ADD KEY IF NOT EXISTS idx_doc_size (file_id, size)`)
    await sql.query(
      `ALTER TABLE snapshots
         ADD COLUMN IF NOT EXISTS checksum BINARY(32) AS (UNHEX(SHA2(contents, 256))) STORED,
         ADD COLUMN IF NOT EXISTS size INT UNSIGNED AS (OCTET_LENGTH(contents)) STORED,
         ADD KEY IF NOT EXISTS idx_hist_checksum (history_id, checksum, size)`)
  },

  change: () => Promise.resolve(),
}
