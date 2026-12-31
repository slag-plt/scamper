import type { CompletionItem, Range } from 'vscode-languageserver-protocol'
import { functionDocSignature } from '../../../../scheme/docstring/render'
import { makeScopeTreeFromProgram } from '../../../../scheme/scope-tree'
import * as A from '../../../../scheme/ast'
import type { Prog } from '../../../../scheme/ast'
import * as SymbolDB from '../../../../scheme/symbol-db'
import { parseProgramFromSource } from '../../../../scheme/lezer-bridge'
import { DocLookup, docOf, functionDocMarkdown } from './docs'
import { rangeAtOffset } from './scope'
import {
  computeLineStarts,
  rangeFromOffsets,
  type RangeMapper,
} from './positions'

// CompletionItemKind values (vscode-languageserver-protocol).
const KIND_FUNCTION = 3
const KIND_VARIABLE = 6
const KIND_MODULE = 9

// The run of identifier characters ending at the cursor (its delimiters mirror
// syntax.grammar's Identifier token). It is what a completion replaces: left to itself,
// the editor takes only the letters after the last hyphen for the word. It also tells a
// qualified `alias.member` mid-word, since a half-typed `alias.` doesn't parse into a
// program.
const TRAILING_TOKEN = /[^\s()[\]{}'";&]*$/

/**
 * Completion candidates in scope at [offset]: everything visible per the scope
 * tree -- builtins from prelude/imported modules, the program's own top-level
 * definitions, and locals (lambda/let/match bindings) enclosing the cursor.
 * Inner bindings shadow outer ones. Documented names carry their signature and
 * docs. The editor filters this list by the typed prefix.
 *
 * @param toRange maps an offset span in `src` to a range in the document, for
 *        the edits a completion carries. Defaults to treating `src` as the
 *        document, which it is unless the caller is analysing inside a context.
 * @param folder the folder that the program is in
 */
export async function completionsFor(
  src: string,
  offset: number,
  toRange: RangeMapper = (from, to) =>
    rangeFromOffsets(from, to, computeLineStarts(src)),
  folder = '',
): Promise<CompletionItem[]> {
  const program = parseProgramFromSource([], src, { folder })
  // Make sure imported file modules are in the symbol DB before we resolve
  // either qualified members or the flat scope tree (both read from it).
  await SymbolDB.loadTransitiveImports(program)

  // Typing `alias.` (a qualified name) offers that module's members instead of
  // the flat scope -- nothing else is in scope after the dot.
  const token = TRAILING_TOKEN.exec(src.slice(0, offset))?.[0] ?? ''
  // Through the caller's mapper: where an edit lands is a fact about the
  // document, which is not always the source being analysed.
  const range = toRange(offset - token.length, offset)
  const qualified = qualifiedMemberCompletions(token, range, program)
  if (qualified !== undefined) {
    return qualified
  }

  const tree = await makeScopeTreeFromProgram(program)
  const scope = tree.getInnermostScope(rangeAtOffset(offset)) ?? tree

  const items: CompletionItem[] = []
  const seen = new Set<string>()
  // A name being bound at the cursor is in scope only because it was typed there.
  const isBeingTyped = ({ range: { begin, end } }: A.Identifier) =>
    begin.idx >= 0 && begin.idx < offset && offset <= end.idx + 1
  for (const id of scope.getVisibleIdentifiers()) {
    // `##...##` names are internal machinery; the first (innermost) binding of
    // a name wins, so later duplicates are dropped.
    if (id.name.includes('##') || isBeingTyped(id) || seen.has(id.name)) {
      continue
    }
    seen.add(id.name)
    items.push({ ...named(id.name, range), ...describe(docOf(program, id)) })
  }
  // Surface qualified-import aliases so the user can discover `alias.member`.
  for (const alias of A.qualifiedImportMap(program).keys()) {
    if (!seen.has(alias)) {
      seen.add(alias)
      items.push({ ...named(alias, range), kind: KIND_MODULE })
    }
  }
  return items
}

/** @returns the completion that puts `label` in place of `range` */
function named(label: string, range: Range): CompletionItem {
  return { label, filterText: label, textEdit: { range, newText: label } }
}

/**
 * When the cursor sits in a qualified name `alias.partial` for a known
 * qualified-import alias, the completion candidates are that module's exported
 * members (as `alias.member`). Returns undefined when not in a qualified
 * context, so the caller falls back to ordinary scope completion.
 *
 * @param token the name so far, which is at `range`
 */
function qualifiedMemberCompletions(
  token: string,
  range: Range,
  program: Prog,
): CompletionItem[] | undefined {
  if (!A.isQualifiedName(token)) {
    return undefined
  }
  const { qualifier } = A.splitQualifiedName(token)
  const imp = A.qualifiedImportMap(program).get(qualifier)
  if (imp === undefined) {
    return undefined
  }
  const items: CompletionItem[] = []
  const seen = new Set<string>()
  for (const member of SymbolDB.namesFrom(imp)) {
    if (member.name.includes('##') || seen.has(member.name)) {
      continue
    }
    seen.add(member.name)
    items.push({
      ...named(`${qualifier}.${member.name}`, range),
      ...describe(docOf(program, member)),
    })
  }
  return items
}

/** The part of a completion item that says what a name is, from its documentation. */
function describe(found: DocLookup | undefined): Partial<CompletionItem> {
  if (found === undefined) return { kind: KIND_VARIABLE }
  return {
    kind: KIND_FUNCTION,
    detail: functionDocSignature(found.doc).split('\n')[0],
    documentation: functionDocMarkdown(found),
  }
}
