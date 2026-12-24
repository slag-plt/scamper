import * as L from '../lpm'
import { Fiber } from '../lpm/fiber.js'
import { runFiberOnScheduler } from '../lpm/run.js'
import { builtinLibs } from '../lpm/builtin-registry.js'
import * as A from '../scheme/ast.js'
import { tokenizeAndParse } from '../scheme/index.js'
import { jsVar } from '../js/index.js'
import {
  FunctionDoc,
  parseFunctionDocFromComments,
} from '../scheme/docstring/docstring.js'
import { ModuleDoc, moduleDocOf } from '../scheme/docstring/module-doc.js'

import { librarySources } from './generated/sources.js'
import { compileLibrary } from './precompile.js'

/**
 * The libraries a library includes, so that importing `image` alone also
 * provides colors, drawings and scenes (#845). It is written here because an
 * `export` lists each name, and `image` passes on all of them.
 */
export const libraryIncludes: ReadonlyMap<string, readonly string[]> = new Map([
  ['image', ['scene', 'drawing', 'color']],
])

/**
 * Runs a standard library module, given as its compiled program in the
 * serialized form of docs/lpm-format.md (see compileLibrary), and snapshots
 * the resulting top-level bindings as a Module.
 */
async function loadLibrary(
  name: string,
  text: string,
  env: L.Env,
): Promise<L.Module> {
  const prog = L.deserializeProg(text)
  // js-var is the FFI root primitive -- it can't be bound via itself, so it's
  // injected directly into every library's load environment (and exported from
  // runtime below, since it carries no export statement).
  const fiber = new Fiber(
    prog,
    env.extendWithTopLevel(['js-var', jsVar]),
    // Every closure this library defines is builtin code: a reduction trace
    // treats a call to it atomically, and the library functions it names in
    // turn are called without their contract checks (see CodeOrigin).
    'builtin',
  )
  // Run it the way any other program runs. Going through the scheduler is what
  // lets a builtin library use a blocking primitive at load time; a hand-stepped
  // fiber cannot service one.
  //
  // The scheduler reports a runtime error and continues at the next statement,
  // which here would install a half-initialized module. A builtin library that
  // fails to load is a bug in Scamper itself, so fail loudly instead -- as the
  // compile-failure check above does.
  const out = new L.LoggingChannel(false, false)
  await runFiberOnScheduler(fiber, { out, err: out })
  if (out.errLog.length > 0) {
    throw new L.ICE(
      'lib.loadLibrary',
      `Failed to run builtin library "${name}": ${out.errLog.join('; ')}`,
    )
  }
  // Every library now declares its exports with `define-export` (see src/lib/*.scm).
  // js-var is injected rather than defined (it's the FFI root, so it can't be
  // bound via itself), so it carries no export statement -- add it explicitly so
  // user code and the scope-checker pick it up.
  //
  // Only runtime exports it, and that one export is enough: runtime is in every
  // program's default environment (Scamper.initialize) and seeds the
  // scope-checker's globals (scope.ts), so js-var is global with no import at
  // all. Adding it to all 14 libraries instead made any two imports collide on
  // it -- one name arriving from two modules is a collision the scope checker
  // rightly reports (#663).
  if (name === 'runtime') {
    fiber.addExports(['js-var'], L.noRange)
  }
  // A native goes by the name that its library gives it, as in an error.
  for (const [x, v] of fiber.topLevelEnv.getTopLevel()) {
    if (L.isJsFunction(v)) L.nameFn(x, v)
  }
  return fiber.getModule()
}

/**
 * Parses every documented top-level define in a library's (pre-lowering)
 * AST into a name -> FunctionDoc map, for the doc registry below. A define
 * with no docstring is simply absent from the map, and a define whose
 * docstring fails to parse is skipped rather than failing the whole library
 * load -- malformed documentation is a documentation-quality issue, not a
 * reason to refuse loading otherwise-working code (see docstring.ts's
 * parseFunctionDocFromComments).
 */
function extractDocs(prog: A.Prog): Map<string, FunctionDoc> {
  const docs = new Map<string, FunctionDoc>()
  for (const stmt of prog) {
    // Libraries document their exports with define-export (see src/lib/*.scm);
    // a plain documented define is still supported for anything not exported.
    if ((stmt.tag !== 'define' && stmt.tag !== 'defexport') || !stmt.docComments) {
      continue
    }
    const { doc } = parseFunctionDocFromComments(stmt.docComments)
    if (doc) {
      docs.set(stmt.name.name, doc)
    }
  }
  return docs
}

interface Docs {
  functions: Map<string, Map<string, FunctionDoc>>
  modules: Map<string, ModuleDoc>
}

let docs: Docs | undefined

/**
 * @returns both doc registries, parsed from the library sources on first use.
 * Only the editor, the docs page and the CLI's --check read them, so a page
 * load or an ordinary run does not pay for them (#489).
 */
function libraryDocs(): Docs {
  if (docs === undefined) {
    const own = new Map<string, Map<string, FunctionDoc>>()
    docs = { functions: new Map(), modules: new Map() }
    for (const [name, src] of librarySources) {
      const { program } = tokenizeAndParse(src, {
        allowInternalNames: name === 'runtime',
      })
      own.set(name, program ? extractDocs(program) : new Map<string, FunctionDoc>())
      const moduleDoc = program ? moduleDocOf(src, program) : undefined
      if (moduleDoc !== undefined) {
        docs.modules.set(name, moduleDoc)
      }
    }
    for (const name of own.keys()) {
      const mods = [...(libraryIncludes.get(name) ?? []), name]
      docs.functions.set(name, new Map(mods.flatMap((mod) => [...(own.get(mod) ?? [])])))
    }
  }
  return docs
}

/**
 * @returns module name -> (binding name -> FunctionDoc) for every builtin
 * library, for consumers that need to read parsed docstrings (e.g. a
 * search/docs viewer) without recompiling library source themselves. A library
 * also has the entries of those it includes (see libraryIncludes). A binding
 * with no documented entry is simply absent, so a two-level
 * `.get(mod)?.get(name)` naturally yields undefined for "no docstring"/"module
 * doesn't exist".
 */
export function docRegistry(): Map<string, Map<string, FunctionDoc>> {
  return libraryDocs().functions
}

/**
 * @returns module name -> its module comment, for every builtin library that
 * has one (#411). A module with no comment is simply absent, so `.get(mod)`
 * yields undefined for both "no module comment" and "no such module" -- the
 * same shape `docRegistry` uses for a function.
 *
 * Beside `docRegistry` rather than folded into it: the two are built together,
 * but every reader wants one or the other and never both in the same
 * expression.
 */
export function moduleDocRegistry(): Map<string, ModuleDoc> {
  return libraryDocs().modules
}

let initialized = false

/**
 * @returns every builtin library's compiled program, in the serialized form.
 * A production build reads them from the module `npm run generate` wrote
 * (#489); development, tests and the CLI compile the sources on the spot, so
 * nothing there can be stale and every run goes through the format.
 */
async function libraryPrograms(): Promise<[string, string][]> {
  // N.B., `typeof` because only a Vite build defines the constant: under tsx
  // (the CLI) it is no name at all.
  if (typeof PRECOMPILED_STDLIB !== 'undefined' && PRECOMPILED_STDLIB) {
    return (await import('./generated/programs.js')).libraryPrograms
  }
  return Promise.all(
    librarySources.map(async ([name, src]): Promise<[string, string]> => [
      name,
      await compileLibrary(name, src),
    ]),
  )
}

/**
 * Loads and runs every builtin library, populating `builtinLibs` (see
 * builtin-registry.ts for why that's a separate shared Map, mutated in place
 * rather than replaced). The doc registries above are built on first use
 * instead, under the same N.B. as this function. Idempotent -- safe to
 * call from multiple entry points (e.g. once from Scamper's own initialize()
 * and once from a test's global setup) without redoing the work.
 *
 * N.B., must be called explicitly, rather than running as a side effect of
 * importing this module (as it used to, via top-level await): src/lib and
 * src/scheme are already mutually circular (see the N.B. on scheme/index.ts's
 * `import { builtinLibs } from "../lib"`), and having this module reach into
 * scheme/docstring/docstring.js -- itself reachable from scheme/index.ts by
 * a different path (docstring.ts -> tags/example-tag.ts -> scheme/index.ts)
 * -- as an eager, load-time side effect hit a second, genuinely
 * unresolvable cycle through some entry points (e.g. a test file statically
 * importing scheme/docstring/param.ts before anything else touches
 * src/lib), under Vitest/vite-node's SSR module loader: one of param.ts's
 * own circular imports (`tokenizeAndParse` from scheme/index.ts) would
 * still be mid-initialization. Deferring all of this to an explicit call,
 * made once by application startup code well after the whole module graph
 * has finished loading, sidesteps it entirely.
 */
export async function initializeLibs(): Promise<void> {
  if (initialized) {
    return
  }
  const programs = new Map(await libraryPrograms())
  // Each library's functions see runtime, the prelude, and the libraries it
  // includes, whatever the program that uses them imports. So those are loaded
  // before it.
  const loaded = new Map<string, L.Module>()
  const load = async (names: string[]) => {
    await Promise.all(names.map(async (name) => {
      const text = programs.get(name)
      if (text === undefined) throw new L.ICE('lib.initializeLibs', `No library "${name}"`)
      const seen = ['runtime', 'prelude', ...(libraryIncludes.get(name) ?? [])]
      const env = seen.reduce((env, lib) => {
        const mod = loaded.get(lib)
        return mod === undefined ? env : env.extendWithImport(mod)
      }, L.Env.empty)
      loaded.set(name, await loadLibrary(name, text, env))
    }))
  }
  await load(['runtime'])
  await load(['prelude'])
  const others = [...programs.keys()].filter((name) => !loaded.has(name))
  await load(others.filter((name) => !libraryIncludes.has(name)))
  await load(others.filter((name) => libraryIncludes.has(name)))
  for (const name of programs.keys()) {
    const mods = [...(libraryIncludes.get(name) ?? []), name].flatMap((n) => loaded.get(n) ?? [])
    builtinLibs.set(name, mods.length > 1 ? L.Module.fromLibs(...mods) : mods[0])
  }
  initialized = true
}

export { builtinLibs }
export default builtinLibs
