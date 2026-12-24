/**
 * The REPL transcript as plain text, for the Copy button (#459).
 *
 * Shaped like what a drag across the entries already puts on the clipboard:
 * each entry's source followed by what it printed, with no prompt markers --
 * the `>` is `user-select: none` -- and no comment prefixes. That is also what
 * the embedded reading widget calls a transcript, so there is one such thing
 * rather than two.
 *
 * The two are not identical, and cannot be: a drag copies the DOM the Vue
 * renderers built, so a drawing (a canvas) copies as nothing at all, while
 * this renders every value as text and so writes the drawing's constructor
 * expression. Its lines are up to 80 columns wide, whatever the window's are.
 * Where they differ, this is the more useful text -- except for a value drawn
 * as nothing at all, which is skipped so that what is copied matches what was
 * on the screen.
 *
 * Framework-free, so it can be tested on plain objects rather than by mounting
 * the window.
 */
import type { Value } from '../../lpm'
import type { ProgramRenderers } from '../../lpm/program-renderers'
import { drawsNothing } from '../../lpm/renderers'
import { valueToString } from '../../scheme/value-layout'
import { currentTheme } from '../../theme'

/** An entry, as the transcript needs to know it. */
export interface TranscriptEntry {
  /** What was typed, or '' for output from something the file left running. */
  source: string
  /** What it printed, errors included, in the order it arrived. */
  values: readonly Value[]
  /** The renderers each of them is shown with, if the program has any. */
  programs?: readonly (ProgramRenderers | undefined)[]
}

/**
 * The most of one value that is copied. A value can be arbitrarily large -- a
 * list of every pixel in an image, say -- and handing tens of megabytes to the
 * clipboard helps nobody. The indentation counts too, and can be most of a value
 * that is nested deep. This bounds what is written, not what is built:
 * the renderer has no limit to pass, so the whole string is rendered and then
 * cut.
 */
const MAX_VALUE_CHARS = 20_000

/** What stands in for the rest of a value too long to copy. */
const ELISION = '...'

/** One value, as the text a person read, capped at {@link MAX_VALUE_CHARS}. */
function renderValue(v: Value, program?: ProgramRenderers): string {
  const text = valueToString(v, { program: program?.restart(currentTheme.value) })
  return text.length <= MAX_VALUE_CHARS
    ? text
    : text.slice(0, MAX_VALUE_CHARS) + ELISION
}

/**
 * `entries` as one block of text: every source line and every result, in the
 * order they happened.
 *
 * The banner is left out on purpose -- it says what the session was seeded
 * from, which is chrome rather than work.
 */
export function transcriptText(entries: readonly TranscriptEntry[]): string {
  const lines: string[] = []
  for (const entry of entries) {
    // An entry with no source is output from something the seeded file left
    // running, so there is nothing typed to write above it.
    if (entry.source.length > 0) {
      lines.push(entry.source)
    }
    for (const [i, value] of entry.values.entries()) {
      // A value the reader saw nothing of contributes nothing to copy. Void is
      // the case: #612 made the web renderers draw it as an empty element, so
      // writing TextRenderer's "void" here would put a word on the clipboard
      // that was never on the screen (#635). The CLI keeps printing it, where
      // there is no hidden element to be had and an autograder reads the text.
      if (drawsNothing(value)) { continue }
      lines.push(renderValue(value, entry.programs?.[i]))
    }
  }
  return lines.join('\n')
}
