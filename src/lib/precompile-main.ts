// `npm run generate-lib-programs`, under tsx: writes src/lib/generated/programs.ts,
// the standard library precompiled, which a production build loads instead of
// compiling every library at startup (#489). Needs generated/sources.ts, which
// `npm run generate` writes first.

import { mkdirSync, writeFileSync } from 'fs'
import { dirname, join } from 'path'
import { fileURLToPath } from 'url'

import { librarySources } from './generated/sources.js'
import { programsModule } from './precompile.js'

const outPath = join(dirname(fileURLToPath(import.meta.url)), 'generated/programs.ts')
mkdirSync(dirname(outPath), { recursive: true })
writeFileSync(outPath, await programsModule(librarySources))
