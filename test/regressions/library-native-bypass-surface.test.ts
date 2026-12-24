import { expect, test } from 'vitest'
import * as A from '../../src/scheme/ast.js'
import { tokenizeAndParse } from '../../src/scheme/index.js'
import { libraryIncludes } from '../../src/lib/index.js'
import { librarySources } from '../../src/lib/generated/sources.js'

// https://github.com/slag-plt/scamper/issues/553
//
// A library definition that names a sibling at top level reaches the value
// *behind* its contract wrapper (see VarHandler, #476), so the docstring
// contract -- which is the only type check most natives have -- does not run
// on that call. That set of natives is the bypass surface, and it is what this
// test pins.
//
// The failure mode is not a native that is unguarded today; the other ~300 are
// recorded as unguarded on purpose. It is someone adding a *new*
// library-internal call to one of them and believing the docstring covers it.
// Computing the surface and comparing it against the table below turns that
// into a test failure that says which native, and asks for a guard or a reason.

/** The sub-expressions of `e`, for the walk below. */
function subExps(e: A.Exp): A.Exp[] {
  switch (e.tag) {
    case 'lit': case 'id': case 'hole': return []
    case 'app': return [e.head, ...e.args]
    case 'lam': case 'anonfn': return [e.body]
    case 'let': return [...e.bindings.map((b) => b.value), e.body]
    case 'begin': case 'and': case 'or': case 'vec': return e.exps
    case 'if': return [e.guard, e.ifB, e.elseB]
    case 'match': return [e.scrutinee, ...e.branches.map((b) => b.body)]
    case 'cond': return e.branches.flatMap((b) => [b.test, b.body])
    case 'obj': return e.pairs.flatMap((p) => [p.key, p.value])
    case 'unknown': return e.parts
  }
}

/** The names `e` applies in operator position, at any depth. */
function appliedNames(e: A.Exp): string[] {
  const here = e.tag === 'app' && e.head.tag === 'id' ? [e.head.name] : []
  return [...here, ...subExps(e).flatMap(appliedNames)]
}

/** The native `(js-var "...")` binds, if `value` is exactly that form. */
function jsVarOf(value: A.Exp): string | undefined {
  const arg = value.tag === 'app' && value.head.tag === 'id'
    && value.head.name === 'js-var' && value.args.length === 1
    ? value.args[0]
    : undefined
  return arg?.tag === 'lit' && typeof arg.value === 'string' ? arg.value : undefined
}

/**
 * Every native reachable without its contract: for each library, the natives
 * its *Scheme-level* definitions (the ones not bound straight to a `js-var`)
 * apply by their top-level names, or by those of a library it includes.
 *
 * @returns native name -> the `module:definition` sites that reach it.
 */
function bypassSurface(): Map<string, string[]> {
  const surface = new Map<string, string[]>()
  const definesOf = new Map(librarySources.map(([mod, src]) => {
    const prog = tokenizeAndParse(src, { allowInternalNames: true }).program ?? []
    return [mod, prog.filter(
      (s): s is A.Define | A.DefineExport => s.tag === 'define' || s.tag === 'defexport',
    )] as const
  }))
  for (const [mod, defines] of definesOf) {
    const inScope = [...(libraryIncludes.get(mod) ?? []), mod].flatMap((m) => definesOf.get(m) ?? [])
    const natives = new Map(
      inScope.flatMap((d) => {
        const native = jsVarOf(d.value)
        return native === undefined ? [] : [[d.name.name, native] as const]
      }),
    )
    for (const d of defines) {
      if (jsVarOf(d.value) !== undefined) { continue }
      for (const name of appliedNames(d.value)) {
        const native = natives.get(name)
        if (native === undefined) { continue }
        const sites = surface.get(native) ?? []
        surface.set(native, [...sites, `${mod}:${d.name.name}`])
      }
    }
  }
  return surface
}

/**
 * The surface as it stands, each native with why a call reaching it without a
 * contract is safe. "guarded" means the native re-narrows its own arguments
 * and raises a ScamperError naming itself; anything else is a reason it needs
 * no guard. A native missing from here fails the test below.
 */
const KNOWN_SURFACE: Record<string, string> = {
  color_colorToRgb: 'guarded',
  color_hsvComplement: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_hsvHue: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_hsvSaturation: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_hsvValue: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_isHsv: 'total: the argument is any',
  color_rgb: 'reached only from the picture of a tree, with components it names',
  color_rgbComplement: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_rgbHue: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_rgbSaturation: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_rgbToHsv: 'reached only from the `color-` procedures, whose own contracts require a color',
  color_rgbValue: 'reached only from the `color-` procedures, whose own contracts require a color',
  drawing_aboveAlign: 'reached only from the picture of a tree, with drawings it made',
  drawing_besideAlign: 'reached only from the picture of a tree, with drawings it made',
  drawing_drawingDescription: 'reached only from the picture of a tree, once `drawing?` has answered #t',
  drawing_drawingHeight: 'reached only from `drawing->scene`, whose own contract requires a drawing, and once `drawing?` has answered #t',
  drawing_drawingQ: 'total: the argument is any',
  drawing_drawingToPixels: 'reached only from `image->pixels`, once `drawing?` has answered #t',
  drawing_drawingWidth: 'reached only from `drawing->scene`, whose own contract requires a drawing, and the picture of a tree, with drawings it made',
  drawing_ellipse: 'reached only from the picture of a tree, with a size it measured',
  drawing_overlay: 'reached only from the picture of a tree, with drawings it made',
  drawing_overlayAlign: 'reached only from the picture of a tree, with drawings it made',
  drawing_path: 'reached only from the picture of a tree, with points it computed',
  drawing_rectangle: 'reached only from the picture of a tree, with a size it computed',
  drawing_redescribe: 'reached only from the picture of a tree, with a drawing it made',
  drawing_solidRectangle: 'reached only from `drawing->scene`, with a size it measured and a color it names',
  drawing_text: 'reached only from the picture of a tree, with what `value->string` gave',
  prelude_append: 'guarded',
  prelude_apply: 'a bytecode closure rather than a Javascript native: it has no arguments of its own to read',
  prelude_car: 'guarded',
  prelude_cdr: 'guarded',
  prelude_cons: 'total: both arguments are any',
  prelude_equalQ: 'total: both arguments are any',
  prelude_error: 'guarded',
  prelude_gt: 'guarded',
  prelude_leq: 'guarded',
  prelude_length: 'guarded',
  prelude_listQ: 'total: the argument is any',
  prelude_listTail: 'guarded: it backs both list-tail and list-drop, which sort reaches (#649)',
  prelude_listTake: 'guarded',
  prelude_listsCars: 'guarded',
  prelude_listsCdrs: 'guarded',
  prelude_listsDone: 'guarded',
  prelude_listToString: 'guarded: it raises on any element that is not a char, which a non-list trips at once',
  prelude_listToVector: 'guarded',
  prelude_lt: 'guarded',
  prelude_makeVector: 'guarded',
  prelude_minus: 'guarded',
  prelude_not: 'guarded: non reaches it, and `!x` coerced a non-boolean rather than complaining',
  prelude_nullQ: 'total: the argument is any',
  prelude_plus: 'guarded',
  prelude_quotient: 'guarded',
  prelude_reverse: 'guarded',
  prelude_stringToList: 'guarded',
  prelude_vectorLength: 'guarded',
  prelude_vectorQ: 'total: the argument is any',
  prelude_vectorRef: 'guarded',
  prelude_vectorSet: 'guarded',
  prelude_vectorToList: 'guarded',
  runtime_nullQ: 'total: the argument is any',
  runtime_optArg: 'contract support: ##checkRest## reaches it only for what is left of a rest parameter',
  runtime_optRest: 'contract support: ##checkRest## reaches it only for what is left of a rest parameter',
  runtime_restError: 'contract support: its job is to raise',
  scene_frozenCopy: 'reached only where a contract or `pixels?` has answered for the pixels',
  scene_pixelsQ: 'total: the argument is any -- it is the `pixels?` predicate itself',
  scene_sceneQ: 'total: the argument is any',
  scene_sceneToPixels: 'reached only where a contract or `scene?` has answered for the scene',
  test_testResultErrorExn: 'guarded',
  test_testResultErrorExpected: 'guarded',
  test_testResultErrorGeneric: 'guarded',
  test_testResultOk: 'guarded',
}

test('#553: a library-internal call to an unguarded native is accounted for', () => {
  // The failure carries the native *and* the definition that reached it, so
  // the fix -- guard the native, or add a line above saying why it needs none
  // -- is the obvious next step rather than a puzzle.
  expect(
    [...bypassSurface().entries()]
      .filter(([native]) => !(native in KNOWN_SURFACE))
      .map(([native, sites]) => `${native}, reached from ${sites.join(', ')}`)
      .sort(),
  ).toEqual([])
})

test('#553: the table above holds no native library code has stopped reaching', () => {
  const surface = bypassSurface()
  expect(Object.keys(KNOWN_SURFACE).filter((n) => !surface.has(n))).toEqual([])
})

test('#553: the surface is computed, not hand-listed', () => {
  // A sanity check on the walk itself: `pixel-map` is a Scheme-level define
  // whose body applies natives by their top-level names, which is the
  // shape the whole test depends on recognising.
  expect(bypassSurface().get('scene_pixelsQ')).toEqual(['image:image?', 'scene:pixel-map'])
})
