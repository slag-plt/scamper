import type { Connection, RowDataPacket } from 'mysql2/promise'

/** One connection and not a pool, for what lasts longer than a query, such as a lock. */
export type Sql = Pick<Connection, 'query'>

/** @returns the one number that `query` answers */
export async function numberFrom(sql: Sql, query: string): Promise<number> {
  const [rows] = await sql.query<RowDataPacket[]>(query)
  return Number(Object.values(rows[0])[0])
}
