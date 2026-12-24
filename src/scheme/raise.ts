import * as LPM from '../lpm'
import { Fiber } from '../lpm/fiber'
import { Frame } from '../lpm/frame'
import * as A from './ast.js'
import { sugarExpr } from './sugar.js'

/**
 * Lifts an LPM pattern back into a scheme-AST pattern (inverse of codegen's lowerPat).
 * @returns the equivalent scheme-AST pattern
 */
function raisePat(pat: LPM.Pat): A.Pat {
  switch (pat.tag) {
    case 'pwild':
      return A.mkPWild(pat.range)
    case 'plit':
      return A.mkPLit(pat.value, pat.range)
    case 'pvar':
      return A.mkId(pat.name, pat.range)
    case 'pctor':
      return A.mkPCtor(A.mkId(pat.name, pat.range), pat.args.map(raisePat), pat.range)
    case 'pvec':
      return A.mkPVec(pat.args.map(raisePat), pat.range)
  }
}

// The name codegen gives every lambda (see codegen.ts); a `define` replaces it
// when it binds one. A closure still carrying it has no name a student wrote,
// so anything showing the name instead of the lambda is showing an internal
// (#569).
const ANONYMOUS = '##anonymous##'

/** @returns true iff `v` is a closure with no Scamper-facing name. */
export function isAnonymousClosure(v: LPM.Value): v is LPM.Closure {
  return LPM.isClosure(v) && (v.name === undefined || v.name === ANONYMOUS)
}

/**
 * @returns the functions that `v` composes, if `compose` or `o` made it. Every
 *          function that `compose` returns runs the same block of its code,
 *          which is how one is known.
 */
export function composedFns(v: LPM.Closure): LPM.Value[] | undefined {
  if (v.origin !== 'builtin') return undefined
  const compose = v.home?.topLevelEnv.lookupFree('compose')
  if (compose === LPM.UNBOUND || !LPM.isClosure(compose)) return undefined
  const target = compose.contractTarget ?? compose
  const made = LPM.isClosure(target) ? target.code.at(0) : undefined
  if (made?.tag !== 'cls' || made.body !== v.code) return undefined
  const fs = v.scope?.values[v.scope.indexOf('fs')]
  return fs !== LPM.HOLE && LPM.isList(fs) ? LPM.listToVector(fs) : undefined
}

/**
 * Rebuilds an evaluated closure as the lambda it was written as, by raising its
 * body against the scopes it captured, or as the call to `compose` that made it.
 * @param env supplies the top-level names the body references, unless the
 *            closure has a module of its own to find them in; its locals are
 *            replaced by the closure's own.
 */
export function closureToLam(
  v: LPM.Closure,
  env: LPM.Env = LPM.Env.empty,
): A.Exp {
  const composed = composedFns(v)
  if (composed !== undefined) {
    return A.mkApp(A.mkId('compose'), valuesToExps(composed, env))
  }
  const bound = v.restParam ? [...v.params, v.restParam] : v.params
  return A.mkLam(
    v.params.map((p) => A.mkId(p)),
    raiseFrame(
      [],
      (v.home?.topLevelEnv ?? env).withScope(v.scope).declareScope(bound),
      v.code.toReversed(),
      env,
    ),
    undefined,
    v.restParam ? A.mkId(v.restParam) : undefined,
    v.provenance,
  )
}

/**
 * @param env the frame the values sit in, for raising a closure's body.
 * @return a stack of expressions created from the given value stack.
 */
export function valuesToExps(
  values: LPM.Value[],
  env: LPM.Env = LPM.Env.empty,
): A.Exp[] {
  return values.map((v) => valueToExp(v, env))
}

/**
 * As {@link valuesToExps}, for one value. A list that holds functions becomes a
 * call to `list`, since as a value it would print each as `[Function: ...]`.
 */
export function valueToExp(v: LPM.Value, env: LPM.Env): A.Exp {
  if (isAnonymousClosure(v)) {
    return closureToLam(v, env)
  } else if (LPM.isFunction(v) && v.name) {
    return nameFor(v.name, v, env)
  } else if (isListWith(v, LPM.isFunction)) {
    return A.mkApp(A.mkId('list'), valuesToExps(LPM.listToVector(v), env))
  } else {
    return A.mkLit(v)
  }
}

/**
 * @param v the function, or the list with a lambda in it, that a trace shows
 *          as `name`.
 * @returns the name, with its definition if there is one to show.
 */
function nameFor(name: string, v: LPM.Value, env: LPM.Env): A.Identifier {
  const definition = definitionOf(name, v, env)
  return definition === undefined
    ? A.mkId(name)
    : { ...A.mkId(name), definition }
}

/**
 * @returns what draws the definition of `name`: the code of `v`, or its own name
 *          if it is a library function that goes by another one here.
 */
function definitionOf(
  name: string,
  v: LPM.Value,
  env: LPM.Env,
): (() => A.Exp) | undefined {
  if (!LPM.isFunction(v)) return () => sugarExpr(valueToExp(v, env))
  if (LPM.isClosure(v) && !isLibraryFunction(v)) {
    return () => sugarExpr(closureToLam(v, env))
  }
  const ownName = v.name
  if (ownName === undefined || ownName === name) return undefined
  const r = env.lookup(ownName)
  return r.found && r.slot === v ? () => A.mkId(ownName) : undefined
}

/** @returns true iff the library defines `v`, and did not make it in a call. */
const isLibraryFunction = (v: LPM.Closure): boolean =>
  v.origin === 'builtin' &&
  v.name !== undefined &&
  v.home?.topLevelEnv.lookupFree(v.name) === v

/** @returns true iff {@link valueToExp} writes out a lambda when it draws `v`. */
const drawsLambda = (v: LPM.Value): boolean =>
  isAnonymousClosure(v) ||
  (isListWith(v, LPM.isFunction) && isListWith(v, drawsLambda))

/** @returns true iff `v` is a list with an element that satisfies `accepts`. */
function isListWith(
  v: LPM.Value,
  accepts: (element: LPM.Value) => boolean,
): v is LPM.Cons {
  if (!LPM.isList(v)) return false
  for (let l: LPM.List = v; l !== null; l = l.tail) {
    if (accepts(l.head)) return true
  }
  return false
}

/**
 * Raises the rest of a frame's code, given what it has worked out so far.
 * @param env what the names in the code stand for.
 * @param program what they stand for in the program that runs. It differs in the
 *                code of a library or of an imported file, which can hold a
 *                function of the program's.
 */
export function raiseFrame(
  values: A.Exp[],
  env: LPM.Env,
  ops: LPM.Ops[],
  program: LPM.Env = env,
): A.Exp {
  for (let i = ops.length - 1; i >= 0; i--) {
    const op = ops[i]
    switch (op.tag) {
      case 'lit': {
        // Only an unfolded call has literals that hold functions (unfold.ts).
        values.push(
          LPM.isFunction(op.value) || isListWith(op.value, LPM.isFunction)
            ? valueToExp(op.value, program)
            : A.mkLit(op.value, op.range, op.provenance),
        )
        break
      }

      case 'var': {
        const r = env.lookup(op.name)
        if (!r.found || r.slot === LPM.HOLE) {
          // Unbound, or a still-unassigned hole: show the name.
          values.push(A.mkId(op.name))
        } else if (LPM.isFunction(r.slot) || drawsLambda(r.slot)) {
          // A function, or a list with a lambda in it: show the name. The lambda
          // may name the list that it is in, so drawing it here might never end.
          values.push(nameFor(op.name, r.slot, program))
        } else {
          // Any other value: substitute it (shows the value in traces, e.g. a
          // let binder that has already been filled).
          values.push(valueToExp(r.slot, program))
        }
        break
      }

      case 'cls': {
        // A lambda that has not run yet shows as the lambda it is, unless it
        // has a name to show instead. Codegen's is the ANONYMOUS placeholder,
        // never a name a student wrote, and showing it hid the whole step
        // (#569). The provenance rides along so sugaring recovers a `#(...)`
        // written as one.
        if (op.name !== undefined && op.name !== ANONYMOUS) {
          values.push(A.mkId(op.name))
          break
        }
        const bound = op.restParam ? [...op.params, op.restParam] : op.params
        values.push(
          A.mkLam(
            op.params.map((p) => A.mkId(p)),
            raiseFrame([], env.declareScope(bound), op.body.toReversed(), program),
            op.range,
            op.restParam ? A.mkId(op.restParam) : undefined,
            op.provenance,
          ),
        )
        break
      }

      case 'ap': {
        const vs = values.splice(-(op.numArgs + 1))
        const head = vs[0]
        const args = op.numArgs === 0 ? [] : vs.slice(1)
        values.push(A.mkApp(head, args, op.range, op.provenance))
        break
      }

      case 'match': {
        const scrutinee = LPM.popRequired(values, 'the raise stack')
        const matches = op.branches.map(([pat, body]) => {
          const bodyExp = raiseFrame(
            [],
            env.declareScope(LPM.patVars(pat)),
            body.toReversed(),
            program,
          )
          return { pat: raisePat(pat), body: bodyExp }
        })
        values.push(A.mkMatch(scrutinee, matches))
        // The scope that the branch taken would add, for `pop-scope` to drop.
        env = env.declareScope([])
        break
      }

      case 'let': {
        // Reconstruct the let so a trace shows per-binding progress: bindings
        // already assigned are omitted (their values substitute into what
        // remains, via the env); the binding in flight shows its current value
        // (reconstructed on the stack); pending bindings show their original
        // value expressions. Still-unassigned binders are declared without a
        // value, so they render as names.
        if (op.idx === 0) {
          const inner = env.declareScope(
            op.bindings.flatMap((b) => LPM.patVars(b.pat)),
          )
          const bindings = op.bindings.map((b) => ({
            pat: raisePat(b.pat),
            value: raiseFrame([], inner, b.value.toReversed(), program),
          }))
          values.push(
            A.mkLet(
              bindings,
              raiseFrame([], inner, op.body.toReversed(), program),
              op.range,
              op.provenance,
            ),
          )
          // As when the `let` runs, its scope lasts until its `pop-scope`. One
          // that is part-way, below, has entered its scope already.
          env = inner
        } else {
          const currentValue = LPM.popRequired(values, 'the raise stack')
          const remaining = op.bindings.slice(op.idx - 1)
          const inner = env.declareScope(
            remaining.flatMap((b) => LPM.patVars(b.pat)),
          )
          const bindings = remaining.map((b, i) => ({
            pat: raisePat(b.pat),
            value:
              i === 0 ? currentValue : raiseFrame([], inner, b.value.toReversed(), program),
          }))
          values.push(
            A.mkLet(
              bindings,
              raiseFrame([], inner, op.body.toReversed(), program),
              op.range,
              op.provenance,
            ),
          )
        }
        break
      }

      case 'if': {
        const guard = LPM.popRequired(values, 'the raise stack')
        const thenExp = raiseFrame([], env, op.thenB.toReversed(), program)
        const elseExp = raiseFrame([], env, op.elseB.toReversed(), program)
        values.push(A.mkIf(guard, thenExp, elseExp, op.range, op.provenance))
        break
      }

      case 'hole': {
        // Only ever reached for a hole that has not run yet -- running one
        // raises -- so it reconstructs as the `??` still standing in the
        // source.
        values.push(A.mkHole(op.range))
        break
      }

      case 'pop-scope': {
        // The end of a `let` or `match`: what follows it is outside its scope.
        env = env.popScope()
        break
      }

      case 'probe': {
        // Not part of what the student wrote; nothing to reconstruct.
        break
      }

      case 'ap-spread': {
        const [fn, args] = values.splice(-2)
        values.push(A.mkApp(A.mkId('apply'), [fn, args]))
        break
      }

      case 'push-handler': {
        // N.B., no-op: the handler value stays on the reconstruction stack (it
        // was left there at runtime too) and is consumed by pop-handler below.
        break
      }

      case 'pop-handler': {
        // with-handler is now an ordinary procedure, reconstructed at its call
        // site, so these bracketing ops are transparent to reconstruction: drop
        // the (peeked) handler value, leaving the guarded result.
        const result = LPM.popRequired(values, 'the raise stack')
        values.pop()
        values.push(result)
        break
      }

    }
  }
  return LPM.popRequired(values, 'the raise stack')
}

export function raiseFrames(frames: Frame[]): A.Exp {
  if (frames.length === 0) {
    throw new LPM.ICE('raiseFrames', 'no frames to raise')
  }
  const lastFrame = frames[frames.length - 1]
  let ret = raiseFrame(
    valuesToExps(lastFrame.values, lastFrame.env),
    lastFrame.env,
    lastFrame.remainingOps(),
  )
  for (let i = frames.length - 2; i >= 0; i--) {
    const values = valuesToExps(frames[i].values, frames[i].env)
    values.push(ret)
    ret = raiseFrame(values, frames[i].env, frames[i].remainingOps())
  }
  return ret
}

export function raiseFiber(fiber: Fiber): A.Exp {
  return raiseFrames(fiber.frames)
}
