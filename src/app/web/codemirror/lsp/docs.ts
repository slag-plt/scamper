import type { MarkupContent } from 'vscode-languageserver-protocol'
import { parseProgramFromSource } from '../../../../scheme/lezer-bridge'
import { docRegistry, moduleDocRegistry } from '../../../../lib'
import * as A from '../../../../scheme/ast'
import {
  FunctionDoc,
  parseFunctionDocFromComments,
} from '../../../../scheme/docstring/docstring'
import { functionDocSignature } from '../../../../scheme/docstring/render'
import type { ModuleDoc } from '../../../../scheme/docstring/module-doc'
import { makeScopeTreeFromProgram } from '../../../../scheme/scope-tree'
import * as SymbolDB from '../../../../scheme/symbol-db'
import type { Export } from '../../../../scheme/symbol-db'
import { resolveBinder } from './scope'

/** The documentation of a name. */
export interface DocLookup {
  doc: FunctionDoc
  /** The library that the program has it from, if it is not its own. */
  module?: string
  /** How to get it, if it is a library's and the program does not have it. */
  note?: string
}

/** @returns the documentation of `binder`, a name that `program` defines or imports */
export function docOf(program: A.Prog, binder: Export): DocLookup | undefined {
  const { name, from } = binder
  if (from !== undefined) {
    // Files have no registered documentation.
    const doc = from.kind === 'builtin' ? docRegistry().get(from.module)?.get(name) : undefined
    return doc && { doc, module: from.module }
  }
  // Compared by identity, since a local variable may have the same name.
  const definition = program.find((stmt): stmt is A.Define | A.DefineExport =>
    (stmt.tag === 'define' || stmt.tag === 'defexport') && stmt.name === binder)
  const { doc } = parseFunctionDocFromComments(definition?.docComments ?? [])
  return doc && { doc }
}

/**
 * @returns how `program`, which does not have `name`, can get it from any of
 *   `libraries`
 */
function howToGet(name: string, libraries: string[], program: A.Prog): string {
  const alias = [...A.qualifiedImportMap(program)]
    .find(([, imp]) => imp.kind === 'builtin' && libraries.includes(imp.module))?.[0]
  if (alias !== undefined) {
    return `**Imported as \`${alias}\`:** write \`${alias}.${name}\` to use this name.`
  }
  const imports = libraries.map((library) => `\`(import ${library})\``).join(' or ')
  return `**Missing import:** add ${imports} to use this name.`
}

/**
 * @returns the documentation of what `name` means at `offset` in `src`. If it
 *   means nothing there, that of a library which has it, since the program may
 *   be missing the import (#881).
 * @param folder the folder that the program is in
 */
export async function lookupFunctionDoc(
  src: string,
  name: string,
  offset: number,
  folder = '',
): Promise<DocLookup | undefined> {
  const program = parseProgramFromSource([], src, { folder })
  // Also reads the files that the program imports, which both cases need.
  const tree = await makeScopeTreeFromProgram(program)
  if (A.isQualifiedName(name)) {
    const { qualifier, member } = A.splitQualifiedName(name)
    const imp = A.qualifiedImportMap(program).get(qualifier)
    const binder = imp && SymbolDB.namesFrom(imp).find((n) => n.name === member)
    return binder && docOf(program, binder)
  }
  // A name in one of these refers to nothing: it is a new field or alias, say.
  const isDeclared = program.some(({ tag, range }) =>
    (tag === 'struct' || tag === 'import') &&
    range.begin.idx <= offset && offset <= range.end.idx)
  if (isDeclared) return undefined
  const binder = resolveBinder(tree, name, offset)
  if (binder !== undefined) return docOf(program, binder)
  const libraries = [...docRegistry()]
  const doc = libraries.find(([, docs]) => docs.has(name))?.[1].get(name)
  // `image` has what `drawing` has, so either would do.
  const same = libraries.filter(([, docs]) => docs.get(name) === doc).map(([module]) => module)
  return doc && { doc, note: howToGet(name, same, program) }
}

/** A module's comment plus the module it belongs to. */
export interface ModuleLookup {
  doc: ModuleDoc
  module: string
}

/**
 * Resolves the module named at `offset` to its module comment (#411).
 *
 * Only inside an import: `(import rex)` and `(import rex r)` both name a module
 * there, and nowhere else does a bare name mean one. Restricting it to the
 * statement is also what keeps a module whose name is also a function's from
 * shadowing that function everywhere else in the file.
 *
 * @param name the identifier under the cursor, which must be the module's name
 *        or the alias it was imported under.
 * @returns the module's comment, or undefined when the offset is not in an
 *          import, names something else in one, or the module says nothing.
 */
export function lookupModuleDoc(
  src: string,
  name: string,
  offset: number,
): ModuleLookup | undefined {
  for (const stmt of parseProgramFromSource([], src)) {
    if (
      stmt.tag !== 'import' ||
      stmt.kind !== 'builtin' ||
      offset < stmt.range.begin.idx ||
      offset > stmt.range.end.idx
    ) {
      continue
    }
    if (stmt.module !== name && stmt.alias !== name) {
      continue
    }
    const doc = moduleDocRegistry().get(stmt.module)
    return doc === undefined ? undefined : { doc, module: stmt.module }
  }
  return undefined
}

/** Renders a module's comment as Markdown: its name, then what it is for. */
export function moduleDocMarkdown(
  module: string,
  doc: ModuleDoc,
): MarkupContent {
  return {
    kind: 'markdown',
    value: ['```scheme', `(import ${module})`, '```', '', doc.description].join(
      '\n',
    ),
  }
}

/**
 * Renders documentation as Markdown: a signature code block, the description,
 * then the library or how to get the name from one.
 */
export function functionDocMarkdown({ doc, module, note }: DocLookup): MarkupContent {
  const parts = [
    '```scheme',
    functionDocSignature(doc),
    '```',
    '',
    doc.description,
  ]
  if (module !== undefined) {
    parts.push('', `_${module}_`)
  }
  if (note !== undefined) {
    parts.push('', note)
  }
  return { kind: 'markdown', value: parts.join('\n') }
}
