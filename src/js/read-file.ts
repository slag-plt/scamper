import * as L from '../lpm'
import MessageRenderer from '../lpm/renderers/message.js'

// Shared by `with-file` and the `file` library, so that both say the same thing
// about a file they cannot read (#812). It lives outside their folders for the
// reason browser.ts does: an export from one becomes a Scamper binding.

/**
 * Loads `filename`, or rejects if it does not exist.
 *
 * N.B., the filesystem is imported lazily, for the reason src/js/file/index.ts
 * gives. The host's own failures (a directory rather than a file, a
 * permission error, ...) are rewritten into a Scamper error: a raw "EISDIR:
 * illegal operation on a directory" is not something to put in front of a
 * student, and the wording would differ between Node and OPFS besides. A
 * ScamperError from the host is passed through untouched: it is already worded
 * for a student and says something more specific than this can (e.g. a name that
 * reaches outside the working directory -- see #340).
 */
export async function readFile(filename: string): Promise<string> {
  const { getFS } = await import('../fs')
  const fs = getFS()
  if (!(await fs.fileExists(filename))) {
    throw new L.ScamperError('Runtime', `File ${MessageRenderer.render(filename)} does not exist`)
  }
  try {
    return await fs.loadFile(filename)
  } catch (e) {
    if (e instanceof L.ScamperError) { throw e }
    throw new L.ScamperError('Runtime', `Could not read the file ${MessageRenderer.render(filename)}`)
  }
}
