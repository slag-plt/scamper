import { readFileSync, readdirSync } from 'fs'
import { expect, test } from 'vitest'
import { libraryStructs } from '../../src/lib/structs'

/** The text of the files under `dir` that end in `suffix`, without their comments. */
function sourceOf(dir: string, suffix: string): string {
  return readdirSync(dir, { recursive: true, encoding: 'utf-8' })
    .filter((file) => file.endsWith(suffix))
    .map((file) => readFileSync(`${dir}/${file}`, 'utf-8').replace(/^\s*(\/\/|;).*$/gm, ''))
    .join('\n')
}

/** @returns every match of `pattern`'s first group in `text` */
const namesIn = (text: string, pattern: RegExp) =>
  [...text.matchAll(pattern)].map((m) => m[1])

const ts = sourceOf('src/js', '.ts') + sourceOf('src/lpm', '.ts')
const scm = sourceOf('src/lib', '.scm')

test('libraryStructs lists every struct that a library makes (#870)', () => {
  const made = [
    // [structKind]: 'a', in a value or a type, which may be 'a' | 'b'
    ...namesIn(ts, /structKind\]\s*[:=]\s*((?:['"][^'"]+['"][\s|]*)+)/g)
      .flatMap((union) => namesIn(union, /['"]([^'"]+)['"]/g)),
    ...namesIn(ts, /mkStruct\(\s*['"]([^'"]+)['"]/g),
    ...namesIn(scm, /^\(struct (\S+)/gm),
    ...namesIn(scm, /runtime_mkCtorFn"\)\s*"([^"]+)"/g),
  ].filter((name) => !name.startsWith('##'))
  expect(made.length).toBeGreaterThan(100)
  // `list` and `vector` are functions with patterns of their own.
  expect(libraryStructs.map((s) => s.name).sort())
    .toEqual([...new Set([...made, 'list', 'vector'])].sort())
})

test('and how many fields those written in Scheme have', () => {
  const structs = [...scm.matchAll(/^\(struct (\S+) \(([^)]*)\)/gm)]
    .map(([, name, fields]) => ({ name, fields: fields.split(/\s+/).filter(Boolean).length }))
  expect(structs.length).toBeGreaterThan(0)
  expect(libraryStructs).toEqual(expect.arrayContaining(structs))
})
