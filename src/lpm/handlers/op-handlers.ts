import { noteCalls, type Call } from '../calls'
import { arityMismatchMsg, FiberSignal, ICE, ScamperError, SuspendSignal } from '../error'
import { Fiber, minorStep, StepResult, traceStep } from '../fiber'
import { Closure, HOLE, JsFunction, Let, Ops, Provenance, Scope, UNBOUND, Value } from '../lang'
import { Frame } from '../frame'
import { Range } from '../range'
import { compileContract, resolveNative } from '../native-contract'
import MessageRenderer from '../renderers/message'
import { isClosure, isJsFunction, isList, letScopeNames, listToVector, mkClosure, pMatch, popRequired, vectorToList } from '../util'

/* Definition */
type OpHandler<T extends Ops['tag']> = (
  op: Extract<Ops, { tag: T }>,
  currFrame: Frame,
  fiber: Fiber,
) => StepResult

/* Handlers */
export const LitHandler: OpHandler<'lit'> = (op, currFrame) => {
  currFrame.values.push(op.value)
  return minorStep
}

export const VarHandler: OpHandler<'var'> = (op, currFrame) => {
  // Where the name is bound was worked out when the program was loaded
  // (resolve.ts): a local is read from its slot, and any other name from the
  // top level and imports alone. An op no program contained, such as the ones
  // prelude builds by hand, is looked up by name instead.
  const env = currFrame.env
  const { depth, index } = op
  let slot: Value | typeof HOLE | typeof UNBOUND
  let local: boolean
  if (depth === undefined || index === undefined) {
    const r = env.lookup(op.name)
    slot = r.found ? r.slot : UNBOUND
    local = r.found && r.local
  } else if (depth < 0) {
    slot = env.lookupFree(op.name)
    local = false
  } else {
    slot = env.localAt(depth, index, op.name)
    local = true
  }
  // A name that does not resolve is reported where it was *written*, `op.range`.
  // The scope check already warns at that same spot before the program runs
  // (scope.ts's `Undefined variable`, which the IDE squiggles), so this is not
  // the student's only signal. What only this error can say is which reference
  // the run actually *reached* -- which of two identical typos. A builtin frame
  // falls back to its call site, as `match`, `let` and `if` do: a library naming
  // a name it cannot see is not something the student can open.
  if (slot === UNBOUND) {
    throw new ScamperError(
      'Runtime',
      `Variable not found: ${op.name}`,
      currFrame.modName,
      currFrame.origin === 'builtin' ? currFrame.callRange : op.range,
    )
  }
  if (slot === HOLE) {
    throw new ScamperError(
      'Runtime',
      `Variable "${op.name}" is referenced before it is defined`,
      currFrame.modName,
      currFrame.origin === 'builtin' ? currFrame.callRange : op.range,
    )
  }
  const value = slot
  // Library code naming another library function by its top-level name gets
  // the value *behind* its contract wrapper (#476). The check exists to
  // describe a student's mistake at their own call site; re-running it on each
  // of `map`'s own steps buys nothing and dominates the cost of every library
  // call. A *local* name is left wrapped: it holds whatever the caller passed
  // in, so `(map char-upcase ...)` still checks each character.
  if (
    currFrame.origin === 'builtin' &&
    !local &&
    isClosure(value) &&
    value.contractTarget !== undefined
  ) {
    currFrame.values.push(value.contractTarget)
    return minorStep
  }
  currFrame.values.push(value)
  return minorStep
}

export const ClsHandler: OpHandler<'cls'> = (op, currFrame) => {
  currFrame.values.push(
    mkClosure(
      op.params,
      op.body,
      // Capture the scopes by reference so a binding filled after this
      // closure is created (letrec) is visible through the shared scopes.
      currFrame.env.scope,
      // TODO: this dummy function should exist until we remove all calls to L.callScamperFn
      () => {
        throw new ICE('Fiber.ClsHandler', 'Closure.call was deprecated!')
      },
      op.name,
      op.restParam,
      // A closure is stamped with the origin of the code that created it (see
      // CodeOrigin) -- the enclosing frame's, so that a lambda a library
      // function builds at *call* time is library code too, exactly as one it
      // defines at load time is. That is what keeps `(list-of number?)`'s
      // result reducing atomically in a trace rather than spilling prelude's
      // `and`/`all-satisfy?` into it, and what lets `vector-map`'s inner loop
      // call `vector-ref` without its contract.
      currFrame.origin,
      // Inherit the enclosing frame's home so a lambda returned by a
      // qualified-module function still resolves the module's siblings.
      currFrame.home,
      // ...and the file it is being written in, so an error inside it names
      // that file rather than whichever one the student calls it from (#557).
      // Library code has no file of its own to name -- it reports its caller's
      // site, and with it that site's file (see applyFn).
      currFrame.origin === 'builtin' ? undefined : currFrame.modName,
      // ...and the derived form it was written as, so a trace that shows this
      // closure sugars it back to that form (see Closure.provenance).
      op.provenance,
    ),
  )
  return minorStep
}

/**
 * The name to blame in an error, or nothing when the only candidate is an
 * internal `##...##` spelling -- one the reader denies a student outright
 * (#532), so naming it describes their mistake with a word they cannot type.
 *
 * The test is load-bearing rather than defensive, with a reason of its own at
 * each of the two call sites below: codegen stamps every lambda with the
 * placeholder `##anonymous##`, which a define then replaces with the Scamper
 * spelling, and Module.registerValue renames each native to its Scamper
 * binding -- so runtime.scm's internal primitives are `##...##`-named at
 * runtime (#683). A lambda the student never named has no name at all, which
 * is why `undefined` is a case here too.
 */
const reportable = (name: string | undefined): string | undefined =>
  name !== undefined && !name.startsWith('##') ? name : undefined

/**
 * Checks a call to a contract wrapper natively (see native-contract.ts).
 * @returns the arguments to apply the wrapped value to, or undefined if the
 *          wrapper must run: the call fails its checks (the wrapper reports
 *          it), or `fn` is not a wrapper that can be checked natively.
 */
function nativelyChecked(fn: Closure, args: Value[]): Value[] | undefined {
  // Only a library wrapper as an importer sees it, re-homed: one built at
  // library load has no home yet, and its re-homed copies are made by
  // spreading it, so a memo written on it would be inherited by every copy.
  const home = fn.home
  if (fn.contract === undefined || home === undefined || fn.origin !== 'builtin') {
    return undefined
  }
  // Memoised on the closure, a local effect that cannot go stale: a home's
  // top level is empty and its imports never change (see Env.rehomeExports).
  if (fn.nativeCheck === undefined) {
    fn.nativeCheck =
      compileContract(fn.contract, (name) => resolveNative(home, name)) ?? null
  }
  return fn.nativeCheck?.(args)
}

/**
 * Calls a native from `currFrame`, giving any error it throws the call site.
 * The JS arm of applyCall, shared with its natively checked contract path.
 * @param wrapperName the name of the library function speaking for `fn`,
 *        usually its contract wrapper, which a thrown error reports in place
 *        of the native's own
 */
function callNative(
  fn: JsFunction,
  args: Value[],
  currFrame: Frame,
  fiber: Fiber,
  siteRange: Range,
  siteModName: string | undefined,
  wrapperName: string | undefined,
): StepResult {
  try {
    currFrame.values.push(fn(...args))
    return traceStep
  } catch (e) {
    if (e instanceof FiberSignal) {
      // A primitive reaching the fiber it applies to, which it has no handle
      // on. It has checked its arguments, so this is the whole of the call:
      // make the change and push the void that such primitives return. The
      // signal is handled here and never escapes.
      e.change(fiber)
      currFrame.values.push(undefined)
      return traceStep
    }
    // Where to point and what to name are two different questions, and the
    // single name test this replaces answered both badly (#591, #592).
    //
    // WHERE is settled by applyCall's `siteRange`: only *library* code lacks a
    // site of its own, so origin decides. An anonymous lambda in prelude.scm
    // is library code just as much as a named one, and a lambda the student
    // named is not library code at all -- the old test read those two alike,
    // so a bare native they called, a struct accessor most visibly, was
    // blamed on the enclosing function's call site rather than their own.
    //
    // WHAT TO NAME is the separate question settled below, and takes the
    // name into account as well as the origin.
    if (e instanceof SuspendSignal) {
      // A blocking primitive is suspending the fiber -- propagate to
      // Scheduler.stepTask (control flow, not an error). The result value is
      // supplied on resume by Fiber.resumeWithValue, not by the push above.
      // Record the call site on the way out: the action's own error is raised
      // later, in the scheduler, with no other route back here (#342).
      e.range ??= siteRange
      e.modName ??= siteModName
      throw e
    }
    if (e instanceof ScamperError) {
      // Fill range/source only when the error didn't set them itself: most JS
      // primitives throw context-free errors (we supply both), but some (e.g.
      // `error`) fix their own source, which we must not clobber.
      //
      // The name to report is the native's own -- the procedure that
      // complained -- except from inside a *named library* frame, which is
      // usually the contract wrapper standing in for it: there the native is
      // reached as `##contract-target##` and still carries its raw Javascript
      // identifier (`prelude_vectorRef`), where the frame carries the
      // Scamper spelling the student wrote. Not every named library frame is
      // a wrapper, so this rule would name a library helper rather than the
      // native -- which is why a bare native with no wrapper to speak for it
      // names itself instead (#633), leaving the rule to the wrapped natives
      // it was written for.
      //
      // When neither candidate is a name a student could have written -- a
      // map literal's `##mkObj##`, say -- no one is named at all: they wrote
      // a form rather than a call, so there is no procedure to blame (#683).
      //
      // A natively checked contract passes its wrapper's name here, as the
      // wrapper's frame would have offered it.
      e.range ??= siteRange
      e.modName ??= siteModName
      e.source ??= wrapperName ?? reportable(fn.name)
      throw e
    } else {
      throw new ScamperError(
        'Runtime',
        `Unexpected error in Javascript function call: ${e instanceof Error ? e.toString() : String(e)}`,
        siteModName,
        siteRange,
        undefined
      )
    }
  }
}

/** Applies `fn`, giving any error it raises the calls it happened in. */
function applyFn(
  fn: Value,
  args: Value[],
  currFrame: Frame,
  fiber: Fiber,
  range: Range,
): StepResult {
  const call = { fn, args }
  try {
    return applyCall(fn, args, currFrame, fiber, range, call)
  } catch (e) {
    noteCalls(e, currFrame, call)
    throw e
  }
}

/**
 * Shared by ApHandler (a statically-known arg count baked into the "ap" op
 * at compile time) and ApSpreadHandler (ap-spread's arg count is only known at
 * runtime, from the length of the spread list) -- both ultimately need the
 * same dispatch: call directly if fn is a JsFunction (rewriting a thrown
 * error's range to the call site), or push a new Frame if fn is a
 * Closure (mirroring what a "cls" body does on every other call), since
 * Closure.call/callScamperFn are permanently disabled for JS code calling
 * back into Scamper.
 *
 * @param call the call as it was made, which is not `fn` and `args` once a
 *        contract wrapper has been skipped.
 */
function applyCall(
  fn: Value,
  args: Value[],
  currFrame: Frame,
  fiber: Fiber,
  range: Range,
  call: Call,
): StepResult {
  // Where, in the student's program, this call really is -- for both arms
  // below, and for the Frame a closure call builds. A call written in library
  // source has no site of its own: `range` points into a .scm of the standard
  // library, and underlining that in their editor is worse than no range at
  // all. Such a call reports the range *its* caller was called from instead,
  // which a chain of library calls passes along (see the Frame below). Keyed
  // on origin rather than on the frame's name, because "is this library code"
  // is what is being asked and an anonymous library lambda answers yes (#591).
  const siteRange = currFrame.origin === 'builtin' ? currFrame.callRange : range
  // ...and which file that site is in. Both arms of the choice above land in
  // the same file -- this frame's own source, or, for library code reporting
  // its caller, the file that caller was reached from -- which is exactly what
  // Frame.modName holds. A range without its file points into whatever the
  // editor happens to be showing (#557).
  const siteModName = currFrame.modName
  if (isJsFunction(fn)) {
    // The wrapper's own Scamper spelling, when a builtin frame has one to
    // offer; the native speaks for itself otherwise.
    const wrapper =
      currFrame.origin === 'builtin' ? reportable(currFrame.name) : undefined
    return callNative(fn, args, currFrame, fiber, siteRange, siteModName, wrapper)
  }
  if (isClosure(fn)) {
    // A contract wrapper whose checks pass natively is skipped: what it guards
    // is applied directly, from this frame, just as the wrapper would apply it
    // -- with the wrapper's name, call site and file for a native, and as a
    // tail call a Scheme target's frame would replace the wrapper's with. A
    // call that fails the checks falls through, and the wrapper reports it.
    const checked = nativelyChecked(fn, args)
    // In a traced run, a call to a library function may become an expression
    // equal to it, which this frame runs instead of calling the function, so
    // that the trace shows its steps. Not if the call failed its contract,
    // which the wrapper reports, nor where the trace shows nothing anyway.
    if (
      fiber.unfold !== undefined &&
      (checked !== undefined || fn.contract === undefined) &&
      !fiber.isHidden()
    ) {
      const unfolding = fiber.unfold(fn, checked ?? args, range)
      if (unfolding !== undefined) {
        currFrame.pushBlk(unfolding.blk)
        return unfolding.shown ? traceStep : minorStep
      }
    }
    if (checked !== undefined) {
      const target = fn.contractTarget
      return isJsFunction(target)
        ? callNative(target, checked, currFrame, fiber, siteRange, siteModName, reportable(fn.name))
        : applyCall(target, checked, currFrame, fiber, range, call)
    }
    // With rest parameters, we have an arity mismatch if we have fewer arguments than the
    // required number or not the exact number if there is no rest parameter.
    if (args.length < fn.params.length ||
        (!fn.restParam && args.length !== fn.params.length)) {
      throw new ScamperError(
        'Runtime',
        // A rest parameter makes the parameter count a floor, not an exact
        // arity: `(max)` requires one argument and accepts any number, so
        // "expected 1 argument" alone read as though a second were an error too
        // (#670). The optional-parameter wrappers reach this through a rest
        // parameter of their own, so they say "at least" as well; their ceiling
        // is ##checkArity##'s separate "at most" message.
        arityMismatchMsg(
          fn.restParam ? 'at least' : 'exactly', fn.params.length, args.length),
        siteModName,
        siteRange,
        // The *callee's* name, not `currFrame.name` (#669). The callee's Frame
        // is built a few lines below, so the frame running here is the *caller*
        // -- `##stmt-0##` for a direct top-level call, or `map` for a lambda
        // passed to it. The js-function rule above reads currFrame.name
        // precisely because there the frame *is* the contract wrapper speaking
        // for the native it wrapped; different site, different right answer.
        reportable(fn.name))
    }
    // The callee sees the closure's captured scopes (shared, so letrec fills
    // are visible) with the parameters as a fresh innermost scope on top. Its
    // free top-level names resolve against the closure's `home` env when set (a
    // qualified-module closure -- see Closure.home), else the running fiber's
    // env (so top-level forward references / letrec keep working). The
    // arguments are the scope's values: `args` is this call's own array.
    const paramScope = fn.restParam === undefined
      ? new Scope(fn.params, args, fn.scope)
      : new Scope(
        [...fn.params, fn.restParam],
        [...args.slice(0, fn.params.length), vectorToList(args.slice(fn.params.length))],
        fn.scope,
      )
    const newFrame = new Frame(
      fn.name ?? '##anonymous##',
      (fn.home ?? fiber.topLevelEnv).withScope(paramScope),
      fn.code,
      // The call site rather than `range`, so a frame this call builds passes
      // the student's own call along to whatever it calls in turn -- and so an
      // error raised deep in the library still points there, which matters all
      // the more now that a library-internal call runs without its contract
      // check and can fail inside the wrapped function (#476).
      siteRange,
      fn.origin ?? 'user',
      fn.home,
      // Library code reports the call site above, so it reports that site's
      // file; any other closure runs its own file's code (see Frame.modName).
      fn.origin === 'builtin' ? siteModName : fn.modName,
    )
    // The calls follow the call site: library code keeps its caller's.
    if (fn.origin !== 'builtin') {
      newFrame.call = call
    } else if (currFrame.origin === 'builtin') {
      newFrame.call = currFrame.call
      newFrame.caller = currFrame.caller
    } else {
      newFrame.call = call
      newFrame.caller = currFrame.call
    }
    if (currFrame.canTailCall()) {
      // tail-call optimize by replacing the current frame (any leftover
      // pop-scope ops would only discard scopes we're dropping with the frame)
      fiber.replaceFrame(newFrame)
    } else {
      fiber.pushFrame(newFrame)
    }
    return traceStep
  }
  throw new ScamperError(
    'Runtime',
    `Not a function or closure: ${MessageRenderer.render(fn)}`,
    siteModName,
    siteRange,
    undefined
  )
}

export const ApHandler: OpHandler<'ap'> = (op, currFrame, fiber) => {
  if (currFrame.values.length < op.numArgs + 1) {
    throw new ICE(
      'Fiber.ApHandler',
      `Not enough values for application: expected ${(op.numArgs + 1).toString()}, currently have ${currFrame.values.length.toString()}`,
    )
  }
  // The function, then its arguments, are the top numArgs + 1 values. One
  // copy, `args`, which the call then owns; popping is cheaper than truncating.
  const values = currFrame.values
  const args = values.slice(values.length - op.numArgs)
  for (let i = 0; i < op.numArgs; i++) {
    values.pop()
  }
  const fn = values.pop()
  return applyFn(fn, args, currFrame, fiber, op.range)
}

export const ApSpreadHandler: OpHandler<'ap-spread'> = (op, currFrame, fiber) => {
  if (currFrame.values.length < 2) {
    throw new ICE(
      'Fiber.ApSpreadHandler',
      `Not enough values for ap-spread: expected 2, currently have ${currFrame.values.length.toString()}`,
    )
  }
  const [fn, argList] = currFrame.values.splice(-2)
  if (!isList(argList)) {
    throw new ScamperError(
      'Runtime',
      `expected a list, received ${MessageRenderer.render(argList)}`,
      currFrame.modName,
      op.range,
      'apply',
    )
  }
  return applyFn(fn, listToVector(argList), currFrame, fiber, op.range)
}

export const MatchHandler: OpHandler<'match'> = (op, currFrame) => {
  // Check length, not `pop() === undefined`: `void` is a legitimate value that
  // *is* `undefined`, so a scrutinee of `void` (e.g. `(let ([_ (display x)])
  // ...)`) must not be mistaken for an empty stack.
  if (currFrame.values.length === 0) {
    throw new ICE('Fiber.MatchHandler', 'Match requires at least one value')
  }
  const scrutinee = currFrame.values.pop()
  // One branch per step, to keep the work quantum small. Which branch is the
  // frame's to say (Frame.opIdx), never `op`'s: the compiled program is shared
  // by every run and every fiber.
  const idx = currFrame.opIdx
  const currBranch = op.branches.at(idx)
  if (!currBranch) {
    // A `match` in library source has no site in the student's program, so a
    // builtin frame blames the call the student wrote instead of prelude.scm,
    // exactly as `applyCall`'s `siteRange` does.
    throw new ScamperError(
      'Runtime',
      'Inexhaustive pattern match failure',
      currFrame.modName,
      currFrame.origin === 'builtin' ? currFrame.callRange : op.range,
      undefined
    )
  }
  const [pat, blk] = currBranch
  const bindings = pMatch(scrutinee, pat)
  if (!bindings) {
    currFrame.reenter(idx + 1)
    // make sure to push the scrutinee back for the next branch!
    currFrame.values.push(scrutinee)
  } else {
    // Push the branch's binders as a fresh scope; the `pop-scope` codegen
    // emits right after this match op discards it once the branch completes.
    currFrame.env = currFrame.env.pushScope(bindings)
    currFrame.pushBlk(blk)
  }
  return traceStep
}

export const LetHandler: OpHandler<'let'> = (op, currFrame) => {
  // letrec: on the first run (idx 0) declare every binder as a HOLE in one
  // shared scope; on each later run, the previous binding's value is on the
  // stack -- match it and fill its holes. Then evaluate the next binding's
  // value (re-entering with idx+1, Frame.reenter) or run the body. The
  // trailing `pop-scope` codegen emits discards the scope after the body.
  const idx = currFrame.opIdx
  if (idx === 0) {
    currFrame.env = currFrame.env.declareScope(letScopeNames(op))
  } else {
    if (currFrame.values.length === 0) {
      throw new ICE('Fiber.LetHandler', 'let binding value missing from the stack')
    }
    const value = currFrame.values.pop()
    const binding = op.bindings[idx - 1]
    // A plain name, the usual binder, matches anything: no pattern to run.
    if (binding.pat.tag === 'pvar') {
      currFrame.env.assign(binding.pat.name, value)
      return enterNext(op, idx, currFrame)
    }
    const bs = pMatch(value, binding.pat)
    if (!bs) {
      // The failing binder's own range, not the whole `let`: `idx` says which
      // binding this is, so the underline can land on the very pattern the
      // message names instead of a form that may span many bindings. A `let`
      // in library source has no site in the student's program, so a builtin
      // frame blames the call they wrote, exactly as `applyCall`'s
      // `siteRange` does.
      throw new ScamperError(
        'Runtime',
        binding.failMsg ?? 'let: value did not match its pattern',
        currFrame.modName,
        currFrame.origin === 'builtin' ? currFrame.callRange : binding.pat.range,
        undefined
      )
    }
    for (const [name, v] of bs) {
      currFrame.env.assign(name, v)
    }
  }
  return enterNext(op, idx, currFrame)
}

/**
 * Runs what follows a `let`'s `idx` bindings being assigned: the next
 * binding's value, coming back to the `let` after it, or else the body.
 */
function enterNext(op: Let, idx: number, currFrame: Frame): StepResult {
  if (idx < op.bindings.length) {
    currFrame.reenter(idx + 1)
    currFrame.pushBlk(op.bindings[idx].value)
  } else {
    currFrame.pushBlk(op.body)
  }
  return traceStep
}

/**
 * The form a non-boolean guard is blamed on.
 *
 * `cond-else` reads `cond`: it is an internal tag marking the clause whose
 * else-branch is an else body, not a form a student writes. Undefined reads
 * `if`, since an `if` straight from the parser carries no provenance -- and so
 * does a library frame, whose derived forms the student wrote no more than the
 * `if` they expand to.
 */
const guardBlame = (p: Provenance | undefined, fromLibrary: boolean): string =>
  p === undefined || fromLibrary ? 'if' : p === 'cond-else' ? 'cond' : p

export const IfHandler: OpHandler<'if'> = (op, currFrame) => {
  // The guard was evaluated inline and is on top of the value stack.
  if (currFrame.values.length === 0) {
    throw new ICE('Fiber.IfHandler', 'if requires a guard value')
  }
  const guard = currFrame.values.pop()
  if (guard === true) {
    currFrame.pushBlk(op.thenB)
  } else if (guard === false) {
    currFrame.pushBlk(op.elseB)
  } else {
    // The message names the form the student wrote -- `and`, `or` or `cond` --
    // rather than the `if` it expanded into (#756); a parsed `if`, and any
    // guard reached inside library code, read `if`.
    //
    // `op.range` is the sub-expression the guard was written in: a parsed
    // `if`'s whole form, and for a derived form the operand or clause that
    // expansion gave this `if` (#762), so a five-clause `cond` underlines the
    // one clause at fault -- the same narrowing `LetHandler` above makes to
    // the failing binder. A builtin frame blames its call site instead, as
    // `MatchHandler` and `HoleHandler` do.
    const fromLibrary = currFrame.origin === 'builtin'
    throw new ScamperError(
      'Runtime',
      `${guardBlame(op.provenance, fromLibrary)}: expected a boolean guard, received ${MessageRenderer.render(guard)}`,
      currFrame.modName,
      fromLibrary ? currFrame.callRange : op.range,
    )
  }
  return traceStep
}

// A hole raises where it was *written*, `op.range`. The fallback to the frame's
// call range covers a builtin frame, whose ops have no source a student wrote;
// a lambda a student did write is user code wherever a library applies it, so
// `(map (lambda (x) ??) (list 1 2))` still blames the lambda body, not `map`.
export const HoleHandler: OpHandler<'hole'> = (op, currFrame) => {
  throw new ScamperError(
    'Runtime',
    'Hole encountered in program!',
    currFrame.modName,
    currFrame.origin === 'builtin' ? currFrame.callRange : op.range,
  )
}

export const PopScopeHandler: OpHandler<'pop-scope'> = (_op, currFrame) => {
  currFrame.env = currFrame.env.popScope()
  return minorStep
}

// N.B., installs the exception handler for the guarded application. The stack is
// [.., handler, fn]: the handler is *peeked* (at -2), not popped -- both it and
// fn stay on the value stack (between here and the matching pop-handler) so
// raise.ts can reconstruct the `with-handler` form and the fiber can find the
// handler on the stack. We record the frame depth and the value-stack depth to
// reset to (dropping both handler and fn) if a ScamperError is raised under the
// guarded application (see Fiber.handleError).
export const PushHandlerHandler: OpHandler<'push-handler'> = (_op, currFrame, fiber) => {
  if (currFrame.values.length < 2) {
    throw new ICE('Fiber.PushHandlerHandler', 'Expected a handler and a guarded function on the stack')
  }
  fiber.handlerStack.push({
    frameDepth: fiber.frames.length,
    baseDepth: currFrame.values.length - 2,
    // The length check above is what makes this safe; `at` would only be
    // narrowed by an assertion saying the same thing less clearly.
    handler: currFrame.values[currFrame.values.length - 2],
  })
  return minorStep
}

// N.B., normal (no-error) completion of a guarded application. The stack is
// [.., handler, result]; drop the handler value and its stack record, leaving
// [.., result].
export const PopHandlerHandler: OpHandler<'pop-handler'> = (_op, currFrame, fiber) => {
  if (currFrame.values.length < 2) {
    throw new ICE(
      'Fiber.PopHandlerHandler',
      'Expected a handler and a result on the stack',
    )
  }
  const result = popRequired(currFrame.values, "the frame's value stack")
  currFrame.values.pop() // drop the (unused) handler value
  currFrame.values.push(result)
  fiber.handlerStack.pop()
  return minorStep
}

export const ProbeHandler: OpHandler<'probe'> = (op, currFrame, fiber) => {
  const wasHidden = currFrame.hidden
  op.fn(currFrame, fiber)
  // A frame coming back into view has something new to show: the value of the
  // part that was hidden (see `quietly` in src/scheme/unfold.ts).
  return wasHidden && !currFrame.hidden ? traceStep : minorStep
}
