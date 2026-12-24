import builtinLibs from '../lib'
import * as A from './ast'
import * as L from '../lpm/lang'
import { Range, behindContracts, isFunction } from '../lpm'
import { ScamperDiagnostic } from './diagnostic.js'
import { parseProgramFromSource } from './lezer-bridge'

// A global collection of external symbols from importable modules.
//
// TODO: I'm pretty sure we need to store more information for each identifier
// but I'll defer those design decisions till later. This is enough to support
// scope checking and the scope tree for now.
let modules: Map<string, Export[]> | undefined

/** A module, as an import names it. A file may have the name of a library. */
export type Source = Pick<A.Import, 'module' | 'kind'>

/** A name that a module exports. */
export interface Export extends A.Identifier {
  /** The module that it is from, if this one only passes it on. */
  from?: Source
}

/**
 * The files whose names are in `modules` but which cannot be imported: they do
 * not parse, or export a name that is not defined.
 */
const broken = new Set<string>()

/** @returns the module map, throwing if the DB has not been initialized */
function table(): Map<string, Export[]> {
  if (!modules) {
    throw new Error('SymbolDB used before initialize()')
  }
  return modules
}

/** Initializes the symbol DB from the loaded builtin libraries (idempotent). */
export function initialize(): void {
  if (modules) {
    return
  }
  modules = new Map<string, Export[]>()
  builtinLibs.forEach((lib, name) => {
    addModule(name, lib)
  })
}

/** Adds `mod`'s binding names to the DB under the given module name. */
export function addModule(name: string, mod: L.Module): void {
  const ids: A.Identifier[] = []
  mod.bindings.forEach((_v, bindingName) => {
    ids.push(A.mkId(bindingName))
  })
  table().set(name, ids)
}

/**
 * Reads and parses a file-system module to its AST, or as much of one as there
 * is if it does not parse, which is what makes it `broken`.
 */
async function parseFile(filename: string): Promise<A.Prog> {
  // N.B., load the file system lazily: importing '../fs' statically would pull
  // the OPFS implementation into this module's graph, and since the test
  // harness's global setup imports this module (for initialize()), that would
  // disturb tests that mock the file system (see test/setup.ts).
  const { getFS } = await import('../fs')
  const src = await getFS().loadFile(filename)
  const diagnostics: ScamperDiagnostic[] = []
  const prog = parseProgramFromSource(diagnostics, src)
  if (diagnostics.length > 0) {
    broken.add(filename)
  } else {
    broken.delete(filename)
  }
  return prog
}

/**
 * @returns what a module exports: the names its `export` / `define-export`
 *   statements declare (the union), and whether all of them are `defined`,
 *   leaving out any that are not. A module with no export statement exports
 *   nothing. Mirrors the runtime (Fiber.getModule). The files it imports must
 *   be in the DB already.
 *
 *   They have no range: theirs are offsets into the module's file, and would be
 *   taken for offsets into the importing one.
 */
function moduleExports(prog: A.Prog): { exports: Export[]; defined: boolean } {
  // Where each name the module can use is from: undefined for its own.
  const sources = new Map<string, Source | undefined>()
  const exported = new Set<string>()
  const define = (name: string) => { sources.set(name, undefined) }
  const bring = ({ module, kind }: Source) => {
    get(module)?.forEach((id) => sources.set(id.name, id.from ?? { module, kind }))
  }
  bring({ module: 'runtime', kind: 'builtin' })
  bring({ module: 'prelude', kind: 'builtin' })
  // Imports come first in a file, so its own definitions win over them.
  for (const stmt of prog) {
    switch (stmt.tag) {
      case 'import':
        if (stmt.alias === undefined) bring(stmt)
        break
      case 'define':
        define(stmt.name.name)
        break
      case 'defexport':
        define(stmt.name.name)
        exported.add(stmt.name.name)
        break
      case 'struct':
        // A struct binds the constructor plus the synthesized `${name}?`
        // predicate and `${name}-${field}` accessors (see expansion.ts); any of
        // them may be named by an export statement.
        define(stmt.name.name)
        define(`${stmt.name.name}?`)
        for (const field of stmt.fields) {
          define(`${stmt.name.name}-${field.name}`)
        }
        break
      case 'export':
        for (const n of stmt.names) {
          exported.add(n.name)
        }
        break
    }
  }
  const names = [...exported]
  return {
    exports: names
      .filter((name) => sources.has(name))
      .map((name) => ({ ...A.mkId(name), from: sources.get(name) })),
    defined: names.every((name) => sources.has(name)),
  }
}

/** @returns the file-import statements in `prog`, in source order */
function fileImportStmts(prog: A.Prog): A.Import[] {
  return prog.filter(
    (stmt): stmt is A.Import => stmt.tag === 'import' && stmt.kind === 'file',
  )
}

/** A file-import failure discovered while loading the transitive import graph. */
export interface ImportFailure {
  /** The module that could not be loaded or parsed. */
  filename: string
  /** The file whose import statement directly referenced it. */
  importer: string
  /** The range of the top-level import that transitively pulled it in. */
  range: Range
}

/**
 * Loads every file transitively imported by `prog` into the DB. A module that
 * is missing is skipped; one that cannot be imported is `isBroken`, and offers
 * the symbols that could still be read.
 *
 * The top-level program's own direct-import failures are reported separately by
 * scope checking (which detects them via the DB entry and the import's own
 * range -- see scope.ts). This function therefore collects only the
 * failures found *below* the top level -- inside an imported file -- which
 * nothing else surfaces, and returns them so the caller can report them.
 *
 * @returns the transitive (non-top-level) import failures encountered
 */
export async function loadTransitiveImports(
  prog: A.Prog,
): Promise<ImportFailure[]> {
  const failures: ImportFailure[] = []
  const seen = new Set<string>()
  // `importer` is the file currently being visited (undefined for the top-level
  // program); `origin` is the top-level import statement whose subtree we're
  // descending (undefined at the top level). Both are set together exactly when
  // we are below the top level.
  const visit = async (
    p: A.Prog,
    importer: string | undefined,
    origin: A.Import | undefined,
  ): Promise<void> => {
    for (const stmt of fileImportStmts(p)) {
      const filename = stmt.module
      if (seen.has(filename)) {
        continue
      }
      seen.add(filename)
      // Below the top level, a missing or broken module is recorded: the
      // diagnostic points at the top-level import that pulled it in (a location
      // in the program being checked) and names the broken file and its direct
      // importer.
      const fail = () => {
        if (importer !== undefined && origin !== undefined) {
          failures.push({ filename, importer, range: origin.range })
        }
      }
      let imported: A.Prog
      try {
        imported = await parseFile(filename)
      } catch {
        fail()
        continue
      }
      // What it imports goes first, since it may pass that on.
      await visit(imported, filename, origin ?? stmt)
      const { exports, defined } = moduleExports(imported)
      table().set(filename, exports)
      if (!defined) {
        broken.add(filename)
      }
      if (isBroken(filename)) {
        fail()
      }
    }
  }
  await visit(prog, undefined, undefined)
  return failures
}

/**
 * @returns whether builtin libraries `a` and `b` both export `name` as the same
 *   value, so the name they share denotes one binding rather than two --
 *   `html` and `reactive` both export `button?`, and deliberately, since a
 *   contract predicate must resolve in the module whose contracts name it
 *   (#682), and `image` exports all that the libraries it includes do (#845). Each library wraps its
 *   own exports in checks built from its own docstrings, so the two wrappers are
 *   never the same object; what they guard is (behindContracts).
 *
 *   Procedures and other objects only, such as the color `transparent`: two
 *   libraries binding a name to equal *numbers* are two bindings that happen to
 *   agree, not one shared native.
 *
 *   False if either module is not a builtin library, or does not export `name`.
 *   That is the conservative answer, and the caller must ensure it is the one a
 *   file module gets -- a file's program has not been run when the importing
 *   program is checked, so there is no value to compare, and a file may be named
 *   after a library (see ImportSource in scope.ts).
 */
export function exportSameBinding(a: string, b: string, name: string): boolean {
  const ba = builtinLibs.get(a)?.bindings
  const bb = builtinLibs.get(b)?.bindings
  // Keyed on `has`, not on a non-undefined value: `void` is a legal binding.
  if (ba === undefined || bb === undefined || !ba.has(name) || !bb.has(name)) {
    return false
  }
  const va = behindContracts(ba.get(name))
  const isObject = typeof va === 'object' && va !== null
  return (isFunction(va) || isObject) && va === behindContracts(bb.get(name))
}

/**
 * @returns whether the file `filename` cannot be imported (see `broken`), so
 *   that only the names that could still be read are in the DB
 */
export function isBroken(filename: string): boolean {
  return broken.has(filename)
}

/** @returns what the given module exports, or undefined if it is absent */
export function get(name: string): Export[] | undefined {
  return table().get(name)
}