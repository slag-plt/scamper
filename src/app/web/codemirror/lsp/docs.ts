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

/** A documentation entry plus the builtin module it came from (undefined for a user definition). */
export interface DocLookup {
  doc: FunctionDoc
  module?: string
}

/** Looks up a name in the builtin doc registry only (no user-source reparse). */
export function findBuiltinDoc(name: string): DocLookup | undefined {
  for (const [module, entries] of docRegistry()) {
    const doc = entries.get(name)
    if (doc !== undefined) {
      return { doc, module }
    }
  }
  return undefined
}

/**
 * Resolves an identifier name to its documentation: first the builtin doc
 * registry (no reparse of the user's buffer), then a top-level `define` with a
 * docstring in the current source.
 */
export function lookupFunctionDoc(
  src: string,
  name: string,
): DocLookup | undefined {
  // A qualified name (`alias.member`) resolves through the module its alias
  // imports, not the flat doc registry.
  if (A.isQualifiedName(name)) {
    return lookupQualifiedDoc(src, name)
  }
  const builtin = findBuiltinDoc(name)
  if (builtin !== undefined) {
    return builtin
  }
  for (const stmt of parseProgramFromSource([], src)) {
    if (
      (stmt.tag === 'define' || stmt.tag === 'defexport') &&
      stmt.name.name === name &&
      stmt.docComments !== undefined
    ) {
      const { doc } = parseFunctionDocFromComments(stmt.docComments)
      if (doc !== undefined) {
        return { doc }
      }
    }
  }
  return undefined
}

/**
 * Resolves a qualified name `alias.member` to its documentation: find the
 * import that introduced `alias`, then look up `member` in that module's doc
 * registry. Only built-in modules carry registered docs; a file module has
 * none, so its members resolve to undefined (no hover).
 */
function lookupQualifiedDoc(src: string, name: string): DocLookup | undefined {
  const { qualifier, member } = A.splitQualifiedName(name)
  const imp = A.qualifiedImportMap(parseProgramFromSource([], src)).get(qualifier)
  if (imp?.kind !== 'builtin') {
    return undefined
  }
  const doc = docRegistry().get(imp.module)?.get(member)
  return doc !== undefined ? { doc, module: imp.module } : undefined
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
  // Nothing to find, so nothing is parsed. Hovering is on the path of every
  // pointer move, and the parse below is O(file size) where the builtin lookup
  // it precedes is a map read -- worth skipping outright while no module
  // carries a comment, which is every module today.
  if (moduleDocRegistry().size === 0) {
    return undefined
  }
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

/** Renders a doc entry as Markdown: a signature code block, the description, then the source module. */
export function functionDocMarkdown(
  doc: FunctionDoc,
  module?: string,
): MarkupContent {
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
  return { kind: 'markdown', value: parts.join('\n') }
}
