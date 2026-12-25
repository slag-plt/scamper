// Prints what `checkDocuments` finds, without names or contents. Run by
// scripts/server/doc-check.

import type { RowDataPacket } from 'mysql2/promise'

import { checkDocuments, CONDITIONS, type Condition } from './check-documents'
import { connect } from './db'
import { databaseUrl } from './env'

/** Those to look into, whose ids are printed. */
const LISTED: Condition[] = ['behind', 'damaged', 'altered', 'refused']

const { sql } = connect(databaseUrl())
try {
  const found = await checkDocuments(sql)
  for (const [condition, meaning] of Object.entries(CONDITIONS)) {
    const ids = found[condition as Condition]
    console.log(`${ids.length.toString().padStart(8)}  ${meaning}`)
    if (ids.length > 0 && LISTED.includes(condition as Condition)) {
      console.log(`${' '.repeat(10)}files.id: ${ids.join(', ')}`)
    }
  }

  // Yjs keeps a trace of all that was ever typed, so a document only grows.
  const [largest] = await sql.query<RowDataPacket[]>(
    `SELECT id, LENGTH(state) AS size, LENGTH(contents) AS text
       FROM documents JOIN files ON id = file_id ORDER BY size DESC LIMIT 3`)
  if (largest.length > 0) console.log('The largest documents:')
  for (const { id, size, text } of largest as Record<string, number>[]) {
    console.log(`${' '.repeat(10)}files.id ${id}: ${size} bytes for ${text} of text`)
  }

  process.exitCode = found.damaged.length + found.altered.length > 0 ? 1 : 0
} catch (error) {
  // Not 1, which says that something is wrong with a file.
  console.error('Could not check:', error instanceof Error ? error.message : error)
  process.exitCode = 2
} finally {
  await sql.end()
}
