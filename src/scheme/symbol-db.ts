import builtinLibs from '../lib'
import type { Struct } from '../lib/structs'
import * as A from './ast'
import { Range, behindContracts, isFunction } from '../lpm'
import { folderOf } from '../fs/fs'
import { ScamperDiagnostic } from './diagnostic.js'
import { parseProgramFromSource } from './lezer-bridge'

// A global collection of external symbols from importable modules. Libraries
// and files are kept apart, since a file may have the name of a library.
//
// TODO: I'm pretty sure we need to store more information for each identifier
// but I'll defer those design decisions till later. This is enough to support
// scope checking and the scope tree for now.
let libraries: Map<string, Export[]> | undefined
const files = new Map<string, FileExports>()

/** A module, as an import names it. A file may have the name of a library. */
export type Source = Pick<A.Import, 'module' | 'kind'>

/** A name that a module exports or that a program has in scope. */
export interface Export extends A.Identifier {
  /** The module that it is from, unless it is defined in the one at hand. */
  from?: Source
}

/** What a file exports, as far as it could be read. */
interface FileExports {
  exports: Export[]
  /** Whether it cannot be imported: it does not parse, or exports a name that is not defined. */
  broken: boolean
  /** The first thing in it that does not parse, if there is one. */
  syntaxError?: ScamperDiagnostic
}

/** The modules whose names every program has without importing them. */
export const alwaysImported: readonly Source[] = [
  { module: 'runtime', kind: 'builtin' },
  { module: 'prelude', kind: 'builtin' },
]

/** Initializes the symbol DB from the loaded builtin libraries (idempotent). */
export function initialize(): void {
  if (builtinLibs.size === 0) {
    throw new Error('SymbolDB initialized before the libraries')
  }
  libraries ??= new Map(
    [...builtinLibs].map(([name, lib]) =>
      [name, [...lib.bindings.keys()].map((x) => A.mkId(x))]),
  )
}

/**
 * Reads and parses a file-system module to its AST, or as much of one as there
 * is if it does not parse.
 */
async function parseFile(
  filename: string,
): Promise<{ prog: A.Prog; syntaxError?: ScamperDiagnostic }> {
  // N.B., load the file system lazily: importing '../fs' statically would pull
  // the OPFS implementation into this module's graph, and since the test
  // harness's global setup imports this module (for initialize()), that would
  // disturb tests that mock the file system (see test/setup.ts).
  const { getFS } = await import('../fs')
  const src = await getFS().loadFile(filename)
  const diagnostics: ScamperDiagnostic[] = []
  const prog = parseProgramFromSource(diagnostics, src, { folder: folderOf(filename) })
  return { prog, syntaxError: diagnostics.at(0) }
}

/** @returns what the module exports, each name with the module that it is from */
export function namesFrom(source: Source): Export[] {
  return (get(source) ?? []).map((name) => ({ ...name, from: name.from ?? source }))
}

/**
 * @returns what each top-level name of `prog` means, outside of any local
 *   scope: the newest definition or import of it. A name imported under an
 *   alias is left out. The files that `prog` imports must be in the DB already.
 */
export function topLevelNames(prog: A.Prog): Map<string, Export> {
  const names = new Map<string, Export>()
  const add = (name: Export) => names.set(name.name, name)
  alwaysImported.flatMap(namesFrom).forEach(add)
  // Imports come first in a file, so its own definitions win over them.
  for (const stmt of prog) {
    switch (stmt.tag) {
      case 'import':
        if (stmt.alias === undefined) namesFrom(stmt).forEach(add)
        break
      case 'define':
      case 'defexport':
        add(stmt.name)
        break
      case 'struct': {
        // As in expansion.ts: also the predicate and an accessor of each field.
        const { name, range } = stmt.name
        add(stmt.name)
        add(A.mkId(`${name}?`, range))
        stmt.fields.forEach((f) => add(A.mkId(`${name}-${f.name}`, f.range)))
        break
      }
    }
  }
  return names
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
  const exported = new Set(prog.flatMap((s) =>
    s.tag === 'defexport' ? [s.name.name]
    : s.tag === 'export' ? s.names.map((n) => n.name)
    : []))
  const known = topLevelNames(prog)
  const exports = [...exported].flatMap((name) => {
    const meaning = known.get(name)
    return meaning === undefined ? [] : [{ ...A.mkId(name), from: meaning.from }]
  })
  return { exports, defined: exports.length === exported.size }
}

/** @returns the structs that `prog` defines, whether or not it is expanded */
function structsIn(prog: A.Prog): Struct[] {
  return prog.flatMap((s) => {
    if (s.tag === 'struct') return [{ name: s.name.name, fields: s.fields.length }]
    // (define S (##mkCtorFn## S (f1 ... fk))), as in expansion.ts
    if (s.tag !== 'define' || s.value.tag !== 'app') return []
    const { head, args } = s.value
    if (head.tag !== 'id' || head.name !== '##mkCtorFn##') return []
    const fields = args[1]
    return fields.tag === 'lit' && Array.isArray(fields.value)
      ? [{ name: s.name.name, fields: fields.value.length }]
      : []
  })
}

/** @returns the file-import statements in `prog`, in source order */
export function fileImportStmts(prog: A.Prog): A.Import[] {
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
  /** The first thing in it that does not parse, if that is why. */
  syntaxError?: ScamperDiagnostic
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
 * @returns the transitive (non-top-level) import failures encountered, and the
 *   structs that `prog` and the files define, exported or not
 */
export async function loadTransitiveImports(
  prog: A.Prog,
): Promise<{ failures: ImportFailure[]; structs: Struct[] }> {
  const failures: ImportFailure[] = []
  const structs = structsIn(prog)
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
      const fail = (syntaxError?: ScamperDiagnostic) => {
        if (importer !== undefined && origin !== undefined) {
          failures.push({ filename, importer, syntaxError, range: origin.range })
        }
      }
      let file: Awaited<ReturnType<typeof parseFile>>
      try {
        file = await parseFile(filename)
      } catch {
        fail()
        continue
      }
      // What it imports goes first, since it may pass that on.
      await visit(file.prog, filename, origin ?? stmt)
      const { exports, defined } = moduleExports(file.prog)
      const { syntaxError } = file
      const broken = syntaxError !== undefined || !defined
      // All at once, since another check may be reading it.
      files.set(filename, { exports, broken, syntaxError })
      // Half a struct may lack fields.
      structs.push(...structsIn(file.prog).map((s): Struct =>
        syntaxError === undefined ? s : { ...s, fields: 'any' }))
      if (broken) {
        fail(syntaxError)
      }
    }
  }
  await visit(prog, undefined, undefined)
  return { failures, structs }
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
 * @returns whether the file `filename` cannot be imported (see `FileExports`),
 *   so that only the names that could still be read are in the DB
 */
export function isBroken(filename: string): boolean {
  return files.get(filename)?.broken ?? false
}

/** @returns the first thing that does not parse in the file `filename`, if there is one */
export function syntaxErrorIn(filename: string): ScamperDiagnostic | undefined {
  return files.get(filename)?.syntaxError
}

/** @returns what the given module exports, or undefined if it is absent */
export function get({ module, kind }: Source): Export[] | undefined {
  if (!libraries) {
    throw new Error('SymbolDB used before initialize()')
  }
  return kind === 'file' ? files.get(module)?.exports : libraries.get(module)
}
