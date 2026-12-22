// Resolves a program's local variables to slots when it is loaded (#792).
//
// Scopes nest as the code that makes them does, so where a local will be found
// -- so many scopes out, at such an index -- is known before the program runs.
// The answer is written onto the ops (`depth`/`index` on each `var`,
// `scopeNames` on each `let`) by lowerProgram and deserializeProg, the only
// writes a program ever gets (#480). Names stay for tracing; nothing here is
// serialized. Hand-built ops nothing loaded are left to run by name.

import * as L from './lang.js'
import { ICE } from './error.js'
import { letScopeNames, patVars } from './util.js'

/** The names of each enclosing scope, innermost last. */
type Scopes = readonly (readonly string[])[]

/**
 * Resolves every `var` op in `prog` (see the top of this file).
 * @returns `prog`, resolved in place
 */
export function resolveProg(prog: L.Prog): L.Prog {
  for (const stmt of prog) {
    switch (stmt.tag) {
      case 'define':
      case 'disp':
      case 'stmtexp':
        // A statement runs at the top level, inside no local scope.
        resolveBlk(stmt.expr, [])
        break
      case 'import':
      case 'export':
        break
    }
  }
  return prog
}

/** The names of the scope a call to a closure built by `op` makes (see applyFn). */
export function paramScopeNames(op: L.Cls): readonly string[] {
  return op.restParam === undefined ? op.params : [...op.params, op.restParam]
}

function resolveBlk(blk: L.Blk, scopes: Scopes): void {
  for (const op of blk) {
    switch (op.tag) {
      case 'var':
        resolveVar(op, scopes)
        break
      case 'cls':
        resolveBlk(op.body, [...scopes, paramScopeNames(op)])
        break
      case 'let': {
        op.scopeNames = letScopeNames(op)
        // letrec: the values are evaluated inside the scope too.
        const inner = [...scopes, op.scopeNames]
        for (const b of op.bindings) {
          resolveBlk(b.value, inner)
        }
        resolveBlk(op.body, inner)
        break
      }
      case 'match':
        for (const [pat, body] of op.branches) {
          resolveBlk(body, [...scopes, patVars(pat)])
        }
        break
      case 'if':
        resolveBlk(op.thenB, scopes)
        resolveBlk(op.elseB, scopes)
        break
      case 'lit':
      case 'ap':
      case 'ap-spread':
      case 'hole':
      case 'pop-scope':
      case 'push-handler':
      case 'pop-handler':
      case 'probe':
        break
    }
  }
}

function resolveVar(op: L.Var, scopes: Scopes): void {
  let depth = -1
  let index = -1
  // A qualified name is never a local: binders can't be qualified.
  if (!op.name.includes('.')) {
    for (let d = 0; d < scopes.length; d++) {
      // The last binding of a name a scope binds twice, as Scope.indexOf.
      const i = scopes[scopes.length - 1 - d].lastIndexOf(op.name)
      if (i >= 0) {
        depth = d
        index = i
        break
      }
    }
  }
  // An op reachable from two places would be right for only one of them.
  if (op.depth !== undefined && (op.depth !== depth || op.index !== index)) {
    throw new ICE('resolveProg', `"${op.name}" resolves two ways: is an op shared?`)
  }
  op.depth = depth
  op.index = index
}
