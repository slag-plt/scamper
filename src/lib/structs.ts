/** A struct, as far as a pattern such as `(point x y)` is concerned. */
export interface Struct {
  name: string
  /** How many fields it has, or 'any' if that varies or is not known here. */
  fields: number | 'any'
}

/** The structs that the libraries make in TypeScript. */
const nativeStructs = [
  // runtime and prelude
  'reactive-file-chooser', 'ref',
  // audio and music
  'audio-pipeline', 'dur', 'dynamics', 'empty', 'event-note', 'instrument', 'mod',
  'note', 'note-event', 'note-freq', 'noteHandlers', 'par', 'percussion',
  'pickup', 'rest', 'sample', 'seq', 'tempo', 'trigger',
  // color, drawing and image
  'above', 'beside', 'ellipse', 'font', 'hsv', 'overlay', 'overlayOffset',
  'path', 'reactive-image-file', 'rectangle', 'rgb', 'rotate', 'text',
  'triangle', 'wedge', 'withDash',
  // data
  'dataset', 'plot',
  // reactive
  'event-button-click', 'event-key-down', 'event-key-up', 'event-mouse-click',
  'event-mouse-hover', 'event-timer', 'subscription',
  // rex
  'regex', 'rex-any-char', 'rex-any-of', 'rex-char-antiset', 'rex-char-range',
  'rex-char-set', 'rex-concat', 'rex-empty', 'rex-none', 'rex-optional',
  'rex-repeat', 'rex-repeat-0', 'rex-string',
  // test and gradescope
  'gradescope-test-result', 'gradescope-test-suite-output',
  'test-result-error-exn', 'test-result-error-expected', 'test-result-error-gen',
  'test-result-ok',
]

/**
 * What a constructor pattern can match without the program defining a struct.
 * The structs are listed here because several have no constructor of that name,
 * such as `event-mouse-click`. test/libs/library-structs.test.ts checks that
 * none is missing.
 */
export const libraryStructs: readonly Struct[] = [
  { name: 'cons', fields: 2 },
  { name: 'pair', fields: 2 },
  // Functions, which have patterns of their own (#867).
  { name: 'list', fields: 'any' },
  { name: 'vector', fields: 'any' },
  // tree.scm and scene.scm
  { name: 'leaf', fields: 0 },
  { name: 'node', fields: 3 },
  { name: 'scene', fields: 3 },
  { name: 'image-at', fields: 3 },
  { name: 'image-at/center', fields: 3 },
  { name: 'bitmap', fields: 3 },
  ...nativeStructs.map((name): Struct => ({ name, fields: 'any' })),
]
