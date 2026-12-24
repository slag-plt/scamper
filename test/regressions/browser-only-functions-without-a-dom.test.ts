// @vitest-environment node
import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness'

// #516: a function that genuinely needs a browser -- one that makes an
// element, plays a sound, or drives an animation frame -- cannot answer the
// way #508's predicates can: there is no canvas to hand back where there is no
// page. What it can do is say so. Before, the first DOM access died as a raw
// `ReferenceError: document is not defined`, naming an identifier the student
// never wrote and pointing at a line of the standard library rather than at
// the call. Gradescope autograders run through the CLI, so this is the message
// an instructor's harness got.
//
// Every function still in that class lives in a library, so reaching one takes
// an `import`: `ignore` was the only one in the prelude, and #596 gave it a
// void return. The guard is therefore less sharp than when it was written -- a
// student has to ask for the library before the message can matter -- but it
// is no narrower, and the `ignore` row below is what keeps the prelude out of
// the class.
//
// N.B., this file overrides the suite's jsdom environment on purpose. Under
// jsdom `document` is defined and these functions work, so a test there could
// not see the bug at all. Node is the CLI's own condition.
const MESSAGE =
  'This function needs a browser, so it does not work on the command line'

/** `fn`'s report, with its range dropped -- see RunOptions.stripRanges. */
async function report(program: string): Promise<string> {
  const out = await runProgram(program, { stripRanges: true })
  return out.join('\n')
}

describe('#516: browser-only functions where there is no DOM', () => {
  test('the browser globals really are absent here', () => {
    expect(typeof document).toBe('undefined')
    expect(typeof window).toBe('undefined')
  })

  // `ignore` was the sharpest case, being the one such function in the
  // prelude -- reachable without importing anything. #596 made it return void
  // rather than a hidden element, so it needs no DOM at all now. Kept as the
  // negative control: this row is what fails if a prelude function starts
  // needing a browser again, which is the only way the rows below stop being
  // the whole story.
  test('ignore needs no browser now that it returns void (#596)', async () => {
    expect(await report('(ignore 5)')).toBe('void')
  })

  // An error would stop a graded file at the call that shows its component, and
  // score it zero whatever its view and update do (#846).
  test('reactive-scene does nothing, and neither do its subscriptions fail', async () => {
    expect(await report(`
(import reactive)
(reactive-scene 0 (lambda (st) (error "called")) (lambda (msg st) st)
  (on-timer 20) (on-mouse-click) (on-mouse-hover) (on-key-down) (on-key-up))
"after"`)).toBe('void\n"after"')
  })

  // The class itself, one row per function, each behind the `import` that
  // brings it into scope. Each is named by `applyFn`, which labels a native's
  // ScamperError with the function the student called -- which is why the
  // guard takes no argument.
  //
  // N.B., the last three check *before* throwing their SuspendSignal, and that is
  // what these three rows pin. Move either guard inside the action and the
  // message and range are unchanged, but the `(image-load)` label is gone: an
  // error raised in the action is reported by the scheduler, which has no frame
  // to name it from.
  test.each([
    ['tag', '(import html)\n(tag "div")'],
    ['audio-context', '(import audio)\n(audio-context 44100)'],
    ['drawing->pixels', '(import image)\n(drawing->pixels (circle 10 "solid" "red"))'],
    ['title', '(import lab)\n(title "A Lab")'],
    ['image-save!', '(import image)\n(image-save! (scene 5 5 null) "a.png")'],
    ['image-load', '(import image)\n(image-load "cat.png")'],
    ['with-image-from-url',
      '(import image)\n(with-image-from-url "http://e.com/a.png" (lambda (c) c))'],
  ])('%s says what is missing instead of naming `document`', async (name, program) => {
    expect(await report(program)).toBe(`Runtime error: (${name}) ${MESSAGE}`)
  })

  // The whole point: no raw Javascript error reaches the student or the
  // instructor.
  test('none of them report a Javascript ReferenceError', async () => {
    const programs = [
      '(import html)\n(button "hi" (lambda () 1))',
      '(import image)\n(image-load "cat.png")',
      '(import reactive)\n(reactive-container 0 (lambda (s) s) (lambda (m s) s))',
    ]
    for (const program of programs) {
      const line = await report(program)
      expect(line).not.toContain('ReferenceError')
      expect(line).toContain(MESSAGE)
    }
  })
})
