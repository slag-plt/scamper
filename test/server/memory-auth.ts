import { betterAuth } from 'better-auth'
import { memoryAdapter } from 'better-auth/adapters/memory'
import type { Pool } from 'mysql2'

import { authOptions, type Auth } from '../../server/src/auth'
import type { Log } from '../../server/src/event-log'

/** Where the server under test says it is. */
export const ORIGIN = 'http://localhost:3000'

/** What signs its sessions. */
export const SECRET = 'a-secret-that-only-the-tests-use'

/**
 * @returns the server's own sign-in, keeping its tables in memory rather than
 *          in MariaDB
 * @param log as for `authOptions`
 * @param origin where it says it is, which decides how it makes its cookies
 */
export function memoryAuth(log?: Pick<Log, 'note'>, origin = ORIGIN) {
  const tables = {
    user: [] as Record<string, unknown>[],
    session: [],
    account: [],
    verification: [],
  }
  const options = authOptions(
    // Never used, since `database` is replaced below.
    // eslint-disable-next-line @typescript-eslint/no-unsafe-class-instance-assignment
    {} as Pool,
    SECRET,
    origin,
    [],
    log,
  )
  const auth: Auth =
    betterAuth({ ...options, database: memoryAdapter(tables) }) as unknown as Auth
  return { auth, tables }
}
