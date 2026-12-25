import * as L from '../../lpm'
import MessageRenderer from '../../lpm/renderers/message.js'
import { fileOfProgram, readingText } from '../read-file.js'

// The `file` library's blocking primitives (issue #315). Each suspends the
// current fiber, hands the scheduler an async filesystem action, and resumes
// with its result as the call's return value (see SuspendSignal / Scheduler
// `block-on`). A rejected action surfaces as a runtime error at the call site,
// catchable by with-handler.
//
// N.B., the filesystem is imported lazily *inside* each action, never at module
// load: this module is pulled in during test setup (library registration), and
// eagerly importing src/fs there would grab the real OPFS out from under tests
// that mock it.

/**
 * Writes `contents` to `file`, creating or overwriting it. See read-file.ts.
 * @param filename what the program calls the file
 */
async function writeFile(file: string, filename: string, contents: string): Promise<void> {
  const { getFS } = await import('../../fs')
  try {
    await getFS().saveFile(file, contents)
  } catch (e) {
    if (e instanceof L.ScamperError) { throw e }
    throw new L.ScamperError('Runtime', `Could not write to the file ${MessageRenderer.render(filename)}`)
  }
}

/**
 * Splits file contents into lines, dropping the single empty element a trailing
 * newline would otherwise produce -- a file ending in "\n" has no final empty
 * line. This is what makes lines->file and file->lines round-trip.
 *
 * N.B., deliberately not data_stringToLines: that one keeps the trailing empty
 * element (its callers want the raw split), and reusing it would make the
 * `file` library depend on `data`.
 */
function splitLines(contents: string): string[] {
  // split always yields at least one element, so no length guard is needed.
  const lines = contents.split(/\r?\n/g)
  if (lines[lines.length - 1] === '') {
    lines.pop()
  }
  return lines
}

export function file_fileExistsQ(filename: string): L.Value {
  const file = fileOfProgram(filename)
  throw new L.SuspendSignal(async () => {
    const { getFS } = await import('../../fs')
    return getFS().fileExists(file)
  })
}

export function file_fileToString(filename: string): L.Value {
  throw new L.SuspendSignal(readingText(filename))
}

export function file_fileToLines(filename: string): L.Value {
  const read = readingText(filename)
  throw new L.SuspendSignal(async () => L.vectorToList(splitLines(await read())))
}

export function file_stringToFile(contents: string, filename: string): L.Value {
  const file = fileOfProgram(filename)
  throw new L.SuspendSignal(async () => {
    await writeFile(file, filename, contents)
    return undefined
  })
}

export function file_linesToFile(lines: L.List, filename: string): L.Value {
  const file = fileOfProgram(filename)
  throw new L.SuspendSignal(async () => {
    // Checked here rather than by a docstring contract: `list?` cannot say
    // "list *of strings*", and a non-string element would otherwise be
    // stringified into the file by join(). Collecting into a string[] (rather
    // than checking in place) is what lets the join below be type-safe.
    const strs: string[] = L.listToVector(lines).map((v) => {
      if (typeof v !== 'string') {
        throw new L.ScamperError(
          'Runtime',
          `lines->file: expected a list of strings, but the list contains ${MessageRenderer.render(v)}`,
        )
      }
      return v
    })
    // Joined with "\n" plus a trailing newline, so the file ends in a newline
    // and file->lines recovers exactly `lines`. An empty list writes an empty
    // file rather than a lone newline.
    await writeFile(file, filename, strs.length === 0 ? '' : `${strs.join('\n')}\n`)
    return undefined
  })
}
