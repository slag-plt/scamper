// What every module needs that talks to the database.

import { setTimeout } from 'node:timers/promises'

import type { QueryError } from 'mysql2'
import type { Connection, Pool as SqlPool, PoolConnection, RowDataPacket } from 'mysql2/promise'

import { ProjectGone } from './stores'

/** One connection and not a pool, for what lasts longer than a query, such as a lock. */
export type Sql = Pick<Connection, 'query'>

/** @returns the one number that `query` answers */
export async function numberFrom(sql: Sql, query: string): Promise<number> {
  const [rows] = await sql.query<RowDataPacket[]>(query)
  return Number(Object.values(rows[0])[0])
}

/**
 * MariaDB stores DATETIME without a zone. Every time written is UTC and every
 * time read is stamped back as UTC, so a server whose clock is local does not
 * silently shift a student's history.
 */
export function toSql(time: Date): string {
  return time.toISOString().slice(0, 23).replace('T', ' ')
}

/** @returns an ISO-8601 UTC timestamp for a DATETIME(3) read back. */
export function fromSql(value: Date | string): string {
  return typeof value === 'string'
    ? `${value.replace(' ', 'T')}Z`
    : value.toISOString()
}

export const DUPLICATE_KEY = 1062

/** For a row that refers to one that is not there. */
const NO_PARENT = 1452

/** What another transaction can do to ours: a deadlock, or a row that it changed. */
const OVERTAKEN = [1213, 1020]

/** How often to try again what others keep getting in the way of. */
export const MAX_TRIES = 4

/** @returns true iff `error` is the database's, with one of `numbers` */
export function isSqlError(error: unknown, ...numbers: number[]): boolean {
  return error instanceof Error
    && numbers.includes((error as Partial<QueryError>).errno ?? 0)
}

/**
 * Does `work`, and again from the start if another transaction got in its way.
 * @throws ProjectGone if what it adds is in a project that is deleted by now
 */
export async function retrying<T>(work: () => Promise<T>): Promise<T> {
  for (let tries = 1; ; tries++) {
    try {
      return await work()
    } catch (error) {
      if (isSqlError(error, NO_PARENT)) throw new ProjectGone()
      if (tries === MAX_TRIES || !isSqlError(error, ...OVERTAKEN)) throw error
      // Each after a different while, or those that met would meet again.
      await setTimeout(Math.random() * 20 * tries)
    }
  }
}

/**
 * Runs `work` in a transaction, which stands unless it answers false or
 * 'overtaken'. It may run more than once: see {@link retrying}.
 * @returns what `work` answered
 */
export function transact<T>(
  sql: SqlPool,
  work: (connection: PoolConnection) => Promise<T>,
): Promise<T> {
  return retrying(() => transactOnce(sql, work))
}

async function transactOnce<T>(
  sql: SqlPool,
  work: (connection: PoolConnection) => Promise<T>,
): Promise<T> {
  const connection = await sql.getConnection()
  try {
    await connection.beginTransaction()
    const answer = await work(connection)
    const stands = answer !== false && answer !== 'overtaken'
    await (stands ? connection.commit() : connection.rollback())
    return answer
  } catch (error) {
    await connection.rollback()
    throw error
  } finally {
    connection.release()
  }
}
