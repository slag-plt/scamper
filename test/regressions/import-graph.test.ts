import { existsSync, readFileSync, statSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { expect, test } from 'vitest'

// The reading widget is one file that other sites load (#704), the CLI runs a
// program, and the rescue page has to open when nothing else does. None of them
// edits a shared document, so none may come to load what that takes (#902).

const root = resolve(__dirname, '../..')

/** @returns what `file` imports or re-exports, apart from types */
function importsOf(file: string): string[] {
  const code = readFileSync(file, 'utf-8')
  const statements =
    /(?:^\s*(?:import|export)\s+(?!type\b)(?:[^'";]*?\sfrom\s+)?|\bimport\(\s*)['"]([^'"]+)['"]/gm
  return [...code.matchAll(statements)].map((match) => match[1])
}

/** @returns the source file that `specifier` names in `from`, or null */
function fileOf(specifier: string, from: string): string | null {
  const path = resolve(dirname(from), specifier.replace(/\?.*$/, ''))
  const candidates = [path, `${path}.ts`, path.replace(/\.js$/, '.ts'), `${path}/index.ts`]
  return candidates.find((name) => existsSync(name) && statSync(name).isFile()) ?? null
}

/** @returns every package that `entry` loads, itself or through other files */
function packagesOf(entry: string): Set<string> {
  const seen = new Set<string>()
  const packages = new Set<string>()
  const visit = (file: string) => {
    if (seen.has(file)) return
    seen.add(file)
    if (!/\.(ts|vue)$/.test(file)) return
    for (const specifier of importsOf(file)) {
      if (!specifier.startsWith('.')) {
        packages.add(specifier)
        continue
      }
      const next = fileOf(specifier, file)
      if (next !== null) visit(next)
    }
  }
  visit(resolve(root, entry))
  return packages
}

const isForSharing = (name: string) =>
  /^(yjs|y-protocols|y-codemirror\.next|lib0|@hocuspocus)(\/|$)/.test(name)

test.each([
  ['src/app/web/embed/embed-entry.ts', '@codemirror/view'],
  ['src/app/cli/index.ts', 'node:fs/promises'],
  ['src/app/files/index.ts', 'jszip'],
  ['src/app/docs/index.ts', 'vue'],
])('%s does not load what shared documents take', (entry, known) => {
  const packages = packagesOf(entry)
  // So that the walk is seen to get somewhere.
  expect([...packages]).toContain(known)
  expect([...packages].filter(isForSharing)).toEqual([])
})

test('the IDE does', () => {
  expect([...packagesOf('src/app/web/ide.ts')].filter(isForSharing)).not.toEqual([])
})
