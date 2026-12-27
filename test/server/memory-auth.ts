import { betterAuth } from 'better-auth'
import { memoryAdapter } from 'better-auth/adapters/memory'
import type { Pool } from 'mysql2'

import { authOptions, type Auth } from '../../server/src/auth'

/** Where the server under test says it is. */
export const ORIGIN = 'http://localhost:3000'

/**
 * @returns the server's own sign-in, keeping its tables in memory rather than
 *          in MariaDB, and with limits on requests, as in production
 * @param noteSignIn as for `authOptions`
 */
export function memoryAuth(noteSignIn?: (userId: string) => Promise<void>) {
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
    'a-secret-that-only-the-tests-use',
    ORIGIN,
    [],
    noteSignIn,
  )
  const auth: Auth = betterAuth({
    ...options,
    database: memoryAdapter(tables),
    rateLimit: { ...options.rateLimit, enabled: true },
  }) as unknown as Auth
  return { auth, tables }
}
