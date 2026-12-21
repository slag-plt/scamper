import * as L from '../lpm'
import { compile } from '../scheme/index.js'

/**
 * @returns builtin library `name`'s source, compiled and in the serialized
 * form of docs/lpm-format.md. Shared by startup in development, tests and the
 * CLI, and by the generator that precompiles the library for a production
 * build (#489), so the two cannot disagree.
 */
export async function compileLibrary(name: string, src: string): Promise<string> {
  // N.B., insertContracts=true: only the standard library gets its exports
  // wrapped with contract checks derived from their docstrings, not
  // arbitrary user programs. A docstring whose signature names something
  // other than the define directly below it fails this load (the ICE below)
  // rather than contracting the wrong function (#479).
  // allowInternalNames is narrower still: the `##...##` shape is reserved for
  // the runtime (see ParseOptions), and runtime.scm is the interop layer that
  // binds those primitives.
  const { prog, diagnostics } = await compile(src, {
    insertContracts: true,
    allowInternalNames: name === 'runtime',
  })
  if (prog === undefined || diagnostics.length > 0) {
    throw new L.ICE(
      'lib.compileLibrary',
      `Failed to compile builtin library "${name}": ${diagnostics.map((d) => d.message).join('; ')}`,
    )
  }
  return L.serializeProg(prog)
}

/** @returns the source of `src/lib/generated/programs.ts`, holding every library in `sources` precompiled. */
export async function programsModule(sources: [string, string][]): Promise<string> {
  // One entry per line, and the array is JSON as well as TypeScript, so a test
  // can read it back without evaluating the module.
  const entries = await Promise.all(
    sources.map(async ([name, src]) =>
      `  [${JSON.stringify(name)}, ${JSON.stringify(await compileLibrary(name, src))}]`),
  )
  return `// GENERATED FILE -- DO NOT EDIT.
// The standard library precompiled for a production build (#489), written by
// \`npm run generate-lib-programs\` from the *.scm files in src/lib.

export const libraryPrograms: [string, string][] = [
${entries.join(',\n')}
]
`
}
