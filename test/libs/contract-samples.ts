// The argument values test/libs/contracts.test.ts (and contract-parity.test.ts)
// feeds every contracted library binding. Four deliberately separate tables, smallest first: a value
// per *predicate*, then the per-module and per-binding corrections that a
// predicate alone cannot express.
//
// Every value is a Scheme *expression*, spliced straight into the generated
// program. Nothing is bound with a preamble `define`, so no name the library
// exports can be shadowed by this file, and a failing program can be printed
// exactly as it ran.

import { expToString } from '../../src/scheme/ast'
import type { DocumentedBinding } from './library-bindings'

/**
 * A file the `file` library's readers are pointed at. Seeded into the
 * in-memory filesystem by contracts.test.ts before the sweep runs: a name that
 * is merely a `string?` is well-typed and still not a file.
 */
export const SAMPLE_FILE = 'contract-sample.txt'

/** What {@link SAMPLE_FILE} holds. */
export const SAMPLE_FILE_CONTENTS = 'one\ntwo\n'

/** A tree with a node at each place down to `depth`, which `bt/trr` needs at 3. */
const fullTree = (depth: number): string =>
  depth === 0
    ? '(leaf)'
    : `(node ${fullTree(depth - 1)} ${fullTree(depth - 1)} 0)`

/**
 * A value satisfying each parameter predicate, keyed by the predicate's exact
 * source text -- so `(or/p pair? nonempty-list?)` is one key rather than
 * something reconstructed from its parts.
 *
 * The `procedure?` sample takes a rest-only argument list, which the grammar
 * admits (see syntax.grammar's ArgList), so one sample satisfies a callback of
 * any arity.
 *
 * N.B., `function` and `list` are deliberately absent: they are not predicates
 * and nothing in `src/lib` binds them, so a docstring naming one makes its
 * definition uncallable. Write `procedure?` and `list?` instead.
 */
export const SAMPLES: Record<string, string> = {
  // prelude
  any: '0',
  'number?': '1',
  'integer?': '1',
  'nonnegative-integer?': '1',
  'positive-integer?': '1',
  'string?': '"abc"',
  'char?': '#\\a',
  'boolean?': '#t',
  'list?': '(list 1 2 3)',
  'vector?': '(vector 1 2 3)',
  'procedure?': '(lambda (& args) 0)',
  '(or/p pair? nonempty-list?)': '(list 1 2 3)',
  'hash?': '(list->hash (list (pair "a" 1)))',
  'ref?': '(ref 0)',

  // image (and canvas, which imports it -- see HELPERS)
  'color?': '"red"',
  'rgb?': '(rgb 0 0 0)',
  'rgb-component?': '0',
  'hsv?': '(hsv 0 0 0)',
  'drawing?': '(solid-square 10 "red")',
  'fill-mode?': '"solid"',
  'font?': '(font "sans-serif")',
  // The shape predicates are structural (#432), so any value of the right shape
  // will do -- a square is a rectangle, and a diamond is a polygon.
  'ellipse?': '(solid-ellipse 10 20 "red")',
  'circle?': '(solid-circle 10 "red")',
  'rectangle?': '(solid-rectangle 10 20 "red")',
  'square?': '(solid-square 10 "red")',
  'isosceles-triangle?': '(solid-isosceles-triangle 10 20 "red")',
  'equilateral-triangle?': '(solid-equilateral-triangle 10 "red")',
  'right-triangle?': '(solid-right-triangle 10 20 "red")',
  'polygon?': '(solid-polygon (list (pair 0 0) (pair 10 0) (pair 5 8)) "red")',
  '(list-of pair?)': '(list (pair 0 0) (pair 10 0) (pair 5 8))',
  'diamond?': '(solid-diamond 10 20 "red")',
  'wedge?': '(solid-wedge 10 90 "red")',

  // scene
  'scene?': '(scene 20 10 (list (image-at 0 0 (scene 5 5 null))))',
  '(list-of placement?)': '(list (image-at 0 0 (scene 5 5 null)))',
  '(or/p drawing? scene?)': '(scene 5 5 null)',

  // music
  'dur?': 'qn',
  'note-value?': '60',
  'mod?': 'percussion',
  'composition?': '(note 60 qn)',

  // rex
  'rex?': '(regex "a")',

  // data
  'dataset?': '(dataset-bar "counts" (list 1 2))',
  'plot?': '(plot-linear (dataset-line "xs" (list (pair 1 1))))',

  // gradescope
  'gradescope-test-result?': '(gradescope-test-result "case" "passed" 1 1 "ok")',
  'gradescope-test-suite-output?':
    '(gradescope-test-suite (list (test-result-ok "ok")))',

  // html, reactive
  'element?': '(tag "div")',
  'text-area?': '(text-area "notes")',
  'button?': '(button "Click" (lambda () #t))',
  // N.B., never on-timer: a timer subscription outlives the test (#375, and
  // the note in test/libs/reactive.test.ts).
  'subscription?': '(on-mouse-click)',

  // audio
  'sample?': '(sample-node (vector 0 0.5))',
  '(or/p audio-node? sample?)': '(sample-node (vector 0 0.5))',

  // tree
  'binary-tree?': '(leaf)',
  'node?': fullTree(3),
}

/**
 * Per-module overrides of {@link SAMPLES}: a predicate's *value* has to be
 * built from what the module under test exports, and two modules can spell the
 * same type differently. `canvas` makes a canvas directly, and `image` is
 * sampled with one converted from a drawing.
 */
export const MODULE_SAMPLES: Record<string, Record<string, string>> = {
  canvas: {
    'canvas?': '(make-canvas 10 10)',
    'pixels?': '(canvas->pixels (make-canvas 2 2))',
  },
  image: {
    'canvas?': '(drawing->canvas (solid-square 10 "red"))',
    'image?': '(solid-square 10 "red")',
  },
}

/**
 * Modules imported *before* the module under test, so the module's own
 * bindings win the name race on anything both export.
 *
 * `canvas` re-exports `drawing?`/`color?`/`font?` as predicates only; the
 * constructors that build those values live in `drawing` and `color`.
 * `reactive`'s `button?` likewise comes from `html`, and its components draw on
 * a canvas. `gradescope` turns `test`'s results into its cases.
 */
export const HELPERS: Record<string, string[]> = {
  canvas: ['color', 'drawing'],
  gradescope: ['test'],
  reactive: ['html', 'canvas'],
}

/**
 * A list on which the accessor `c<letters>r` succeeds, matched to the
 * accessor's own nesting: reading the letters left to right, each `a` wraps
 * what is left in a list (so `car` reaches it) and each `d` prepends an
 * element (so `cdr` reaches it). The accessor applies its letters
 * right-to-left, which is why this builds them the other way.
 */
function accessorArg(letters: string): string {
  let arg = '(list 1 2)'
  for (const letter of letters) {
    arg = letter === 'a' ? `(list ${arg} 9)` : `(cons 9 ${arg})`
  }
  return arg
}

/** Every `c[ad]+r` accessor name of up to `depth` letters, shortest first. */
function accessorNames(depth: number): string[] {
  let letters = ['a', 'd']
  const names: string[] = []
  for (let i = 1; i <= depth; i++) {
    names.push(...letters.map((l) => `c${l}r`))
    letters = letters.flatMap((l) => [`a${l}`, `d${l}`])
  }
  return names
}

/**
 * The 30 `c[ad]+r` accessors' arguments, generated rather than written out:
 * they differ only in the nesting their name asks for, and all 30 share one
 * `(or/p pair? nonempty-list?)` predicate that says nothing about it.
 */
const ACCESSOR_ARGS: [string, string[]][] = accessorNames(4).map((name) => [
  `prelude:${name}`,
  [accessorArg(name.slice(1, -1))],
])

/**
 * Whole argument tuples for the bindings whose type-correct default is
 * semantically wrong -- an index out of range, a comparator of the wrong
 * arity, a list of the wrong element type. An *override*, not an exception:
 * the binding is still asserted on, just with an argument it can actually use.
 *
 * Positional, and as long as the signature: every fixed parameter, then every
 * optional one, then one rest argument if the signature declares a rest
 * parameter (which the zero-rest test drops -- see contracts.test.ts).
 */
export const ARGS = new Map<string, string[]>([
  ...ACCESSOR_ARGS,

  // prelude: well-typed arguments that mean something the function can use.
  // `make-hash` takes alternating keys and values, so its rest argument is a
  // pair of entries rather than one -- see REST_WIDTH below.
  ['prelude:make-hash', ['"a"', '1']],
  ['prelude:with-handler', ['(lambda (msg) msg)', '(lambda () 0)']],
  ['prelude:quotient', ['7', '2']],
  ['prelude:remainder', ['7', '2']],
  ['prelude:modulo', ['7', '2']],
  ['prelude:string->number', ['"1"', '10']],
  ['prelude:digit-value', ['#\\5']],
  ['prelude:list->string', ['(list #\\a #\\b)']],
  ['prelude:vector->string', ['(vector #\\a #\\b)']],
  ['prelude:list->hash', ['(list (pair "a" 1))']],
  ['prelude:assoc-key?', ['"a"', '(list (pair "a" 1))']],
  ['prelude:assoc-ref', ['"a"', '(list (pair "a" 1))']],
  ['prelude:assoc-set', ['"a"', '2', '(list (pair "a" 1))']],
  ['prelude:hash-ref', ['(list->hash (list (pair "a" 1)))', '"a"']],
  ['prelude:sort', ['(list 3 1 2)', '(lambda (a b) (< a b))']],
  ['prelude:filter', ['(lambda (x) #t)', '(list 1 2 3)']],
  // The generic `procedure?` sample returns 0, and Scamper has no truthiness:
  // these two test each element with `if`, so the predicate has to be one.
  ['prelude:andmap', ['(lambda (x) #t)', '(list 1 2 3)']],
  ['prelude:ormap', ['(lambda (x) #t)', '(list 1 2 3)']],
  ['prelude:vector-filter', ['(lambda (x) #t)', '(vector 1 2 3)']],
  ['prelude:string-map', ['(lambda (c) c)', '"abc"']],
  ['prelude:fold', ['(lambda (acc x) acc)', '0', '(list 1 2 3)']],
  ['prelude:fold-left', ['(lambda (acc x) acc)', '0', '(list 1 2 3)']],
  ['prelude:fold-right', ['(lambda (x acc) acc)', '0', '(list 1 2 3)']],
  ['prelude:reduce', ['(lambda (a b) a)', '(list 1 2 3)']],
  ['prelude:reduce-left', ['(lambda (a b) b)', '(list 1 2 3)']],
  ['prelude:reduce-right', ['(lambda (a b) b)', '(list 1 2 3)']],
  ['prelude:tally', ['(list 1 2 3)', '(lambda (x) #t)']],
  // A generic `integer?` sample would cap the stack at one frame, for every
  // statement after this one in the generated program.
  ['prelude:set-maximum-recursion-depth!', ['10000']],

  // drawing: a "list" that has to hold points, and an "align" that has to be one
  // of the three words the function knows.
  ['drawing:path', ['10', '10', '(list (pair 0 0) (pair 10 10))', '"solid"', '"red"', '1']],
  ['drawing:with-dash', ['(list 5 5)', '(solid-square 10 "red")']],
  ['drawing:beside/align', ['"top"', '(solid-square 10 "red")']],
  ['drawing:above/align', ['"left"', '(solid-square 10 "red")']],
  ['drawing:overlay/align', ['"left"', '"top"', '(solid-square 10 "red")']],

  // color: a string that is a color's name, or its hex digits.
  ['color:color-name->rgb', ['"red"']],
  ['color:find-colors', ['"red"']],
  ['color:hex->component', ['"0a"']],
  ['color:hex->rgb', ['"ff8000"']],

  // canvas: dimensions that have to match a buffer, and a path that is a list of
  // points, like drawing's.
  ['canvas:pixel-map', ['(lambda (c) c)', '(drawing->canvas (solid-square 4 "red"))']],
  [
    'canvas:pixels->canvas',
    ['(canvas->pixels (drawing->canvas (solid-square 2 "red")))', '2', '2'],
  ],
  [
    'canvas:canvas-set-pixels!',
    [
      '(drawing->canvas (solid-square 2 "red"))',
      '(canvas->pixels (drawing->canvas (solid-square 2 "red")))',
    ],
  ],
  [
    'canvas:canvas-path!',
    ['(make-canvas 10 10)', '(list (pair 0 0) (pair 10 10))', '"solid"', '"red"'],
  ],

  // data: a string that is actually delimited, and lists whose *elements* the
  // natives read -- numbers, pairs, or triples, which the generic `list?`
  // sample `(list 1 2 3)` is not for most of these.
  ['data:parse-csv', ['"name,age\\nAlice,30"']],
  ['data:with-plot-options', ['(list (pair "x-min" 0))', '(plot-linear (dataset-line "xs" (list (pair 1 1))))']],
  ['data:with-dataset-options', ['(list (pair "border-color" "red"))', '(dataset-bar "counts" (list 1 2))']],
  ['data:plot-linear', ['(dataset-line "xs" (list (pair 1 1)))']],
  ['data:plot-category', ['(list "a" "b")', '(dataset-bar "counts" (list 1 2))']],
  ['data:plot-radial', ['(list "a" "b")', '(dataset-bar "counts" (list 1 2))']],
  ['data:dataset-line', ['"xs"', '(list (pair 1 1))']],
  ['data:dataset-bar', ['"counts"', '(list 1 2)']],
  ['data:dataset-scatter', ['"points"', '(list (pair 1 1))']],
  ['data:dataset-bubble', ['"bubbles"', '(list (list 1 2 3))']],
  ['data:dataset-pie', ['"shares"', '(list 1 2)']],
  ['data:dataset-polar', ['"shares"', '(list 1 2)']],
  ['data:dataset-radar', ['"scores"', '(list 1 2)']],

  // file: a name that is merely a string is not a file, and "lines" are strings.
  ['file:file->string', [`"${SAMPLE_FILE}"`]],
  ['file:file->lines', [`"${SAMPLE_FILE}"`]],
  ['file:lines->file', ['(list "one" "two")', '"written.txt"']],
  ['prelude:with-file', [`"${SAMPLE_FILE}"`, '(lambda (contents) 0)']],

  // image's file bindings name a file rather than merely a string, and
  // image-save! reads the format off the extension, which "abc" does not have.
  // Both write through the in-memory backend contracts.test.ts installs.
  [
    'image:image-save!',
    ['(drawing->canvas (solid-square 10 "red"))', '"contract-output.png"'],
  ],
  // Deliberately absent: jsdom settles no image decode, so a file that *is*
  // there hangs forever while a missing one reports cleanly -- after the
  // contract has run. See ENVIRONMENTAL in contracts.test.ts.
  ['image:image-load', ['"no-such-image.png"']],

  // gradescope: a suite is built out of test results.
  ['gradescope:gradescope-test-suite', ['(list (test-result-ok "ok"))', '0.99']],
  ['gradescope:gradescope-test-result', ['"case"', '"passed"', '1', '1', '"ok"']],

  // music: a sample of numbers, not the generic vector.
  ['music:note-handlers', ['(vector (lambda (msg) 0))']],
  ['reactive:on-note', ['(vector (lambda (msg) 0))']],

  // audio: numbers in [-1.0, 1.0], which the generic `vector?` sample
  // `(vector 1 2 3)` is not.
  ['audio:sample-node', ['(vector 0 0.5)']],

  // reactive: a component's view draws and its update returns a state.
  [
    'reactive:reactive-canvas',
    [
      '10', '10', '0',
      '(lambda (st canv) (canvas-rectangle! canv 0 0 10 10 "solid" "red"))',
      '(lambda (msg st) st)',
      '(on-mouse-click)',
    ],
  ],
  [
    'reactive:reactive-container',
    ['0', '(lambda (st) (tag "div"))', '(lambda (msg st) st)', '(on-mouse-click)'],
  ],

  // test: a real comparator and a real thunk, so a case actually runs.
  ['test:test-case', ['"adds"', 'equal?', '4', '(lambda () (+ 2 2))']],
  ['test:test-exn', ['"raises"', '(lambda () (error "boom"))']],
])

/**
 * How many trailing entries of an {@link ARGS} tuple make up *one* rest
 * argument. One unless named here.
 *
 * The zero-rest sweep (contracts.test.ts) drops the rest argument to build the
 * empty call, which assumes a rest parameter collects its arguments one at a
 * time. `make-hash` collects them in pairs -- a key and the value after it --
 * so dropping a single entry leaves `(make-hash "a")`, which is neither the
 * full call nor the empty one, and raises for a reason the sweep is not
 * asking about. The empty call `(make-hash)` is fine, which is the claim that
 * tier's test exists to make.
 */
export const REST_WIDTH = new Map<string, number>([['prelude:make-hash', 2]])

/***** Building a binding's arguments *****************************************/

/** A binding's key in every table here: `<module>:<name>`. */
export const key = (b: DocumentedBinding): string => `${b.module}:${b.name}`

/**
 * `table[k]`, when the table actually has that key. An index signature types
 * every lookup as present, which it is not -- and a bare `table[k]` would
 * reach Object.prototype's own members for a predicate spelled `constructor`.
 */
export function lookup<T>(table: Record<string, T>, k: string): T | undefined {
  return Object.hasOwn(table, k) ? table[k] : undefined
}

/** The sample value for `predicate` in `module`, or undefined if there is none. */
function sampleFor(module: string, predicate: string): string | undefined {
  const overrides = lookup(MODULE_SAMPLES, module)
  const perModule =
    overrides === undefined ? undefined : lookup(overrides, predicate)
  return perModule ?? lookup(SAMPLES, predicate)
}

/** A binding's parameters in call order: fixed, then optional, then rest. */
export function allParams(b: DocumentedBinding) {
  return [
    ...b.doc.params,
    ...b.doc.optParams,
    ...(b.doc.restParam ? [b.doc.restParam] : []),
  ]
}

/**
 * The arguments to apply `b` to: its own override if it has one, else one
 * sample per documented parameter. `missing` names the predicate that has no
 * sample, which is a hole in contract-samples.ts rather than a library fault.
 */
export function argsFor(b: DocumentedBinding): { args?: string[]; missing?: string } {
  const override = ARGS.get(key(b))
  if (override !== undefined) {
    return { args: override }
  }
  const args: string[] = []
  for (const p of allParams(b)) {
    const pred = expToString(p.predicate)
    const sample = sampleFor(b.module, pred)
    if (sample === undefined) {
      return { missing: pred }
    }
    args.push(sample)
  }
  return { args }
}
