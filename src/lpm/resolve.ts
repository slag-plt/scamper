// Resolves a program's local variables to slots when it is loaded (#792).
//
// Every scope a program makes as it runs -- a call's parameters, a `let`'s
// binders, a `match` branch's pattern variables -- has names fixed by the code
// that makes it, and scopes nest as that code does. So where a variable will
// be found is a fact about the program: so many scopes out from the innermost,
// at such an index in that one. Working it out once here turns each local
// reference from a search by name into two array reads (Env.localAt).
//
// The result is written onto the program's own ops: `depth` and `index` on
// each `var`, and `scopeNames` on each `let`. This is the one time a program
// is written to, as it is loaded -- by codegen's lowerProgram and by
// deserializeProg -- since one program is shared by every run once loaded
// (#480). The names stay, for tracing and errors, and nothing here is
// serialized. Code nothing loaded, such as the ops prelude builds by hand, is
// left unresolved and looked up by name.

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
