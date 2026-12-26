// Brings the server's own tables up to date, as the server also does when it starts.
// The `migrate` container runs this after BetterAuth's migrations, before the old server is
// replaced: see scripts/server/db-migrate.

import { applySchema } from './db'
import { databaseUrl } from './env'

await applySchema(databaseUrl())
