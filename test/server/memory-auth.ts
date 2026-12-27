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
 *          in MariaDB, and with limits on requests, as in production
 * @param log as for `authOptions`
 */
export function memoryAuth(log?: Pick<Log, 'note'>) {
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
    ORIGIN,
    [],
    log,
  )
  const auth: Auth = betterAuth({
    ...options,
    database: memoryAdapter(tables),
    rateLimit: { ...options.rateLimit, enabled: true },
  }) as unknown as Auth
  return { auth, tables }
}
