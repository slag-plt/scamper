import * as A from '../../../../scheme/ast'
import { Range, mkLoc, mkRange } from '../../../../lpm'
import { ScopeTree } from '../../../../scheme/scope-tree'
import type { Export } from '../../../../scheme/symbol-db'

/** A zero-width range at [offset], for scope containment queries (compared by idx). */
export function rangeAtOffset(offset: number): Range {
  const loc = mkLoc(0, 0, offset)
  return mkRange(loc, loc)
}

/**
 * The binder that [name] resolves to at [offset], or undefined if it isn't
 * bound there. Visible identifiers are ordered innermost-first, so the first
 * match is the one in scope (respecting shadowing).
 */
export function resolveBinder(
  tree: ScopeTree,
  name: string,
  offset: number,
): Export | undefined {
  const scope = tree.getInnermostScope(rangeAtOffset(offset)) ?? tree
  return scope.getVisibleIdentifiers().find((id) => id.name === name)
}

/** Whether a binder has a real source location (builtins/imports carry noRange). */
export function hasSourceRange(binder: A.Identifier): boolean {
  return binder.range.begin.idx >= 0
}
