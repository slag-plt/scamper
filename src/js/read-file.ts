import { resolveName, type FS } from '../fs/fs.js'
import * as L from '../lpm'
import MessageRenderer from '../lpm/renderers/message.js'

// Shared by `with-file`, `image-load` and the `file` library, so that they look
// in the same place and say the same thing about a file they cannot read (#812).
// It lives outside their folders for the reason browser.ts does: an export from
// one becomes a Scamper binding.

/**
 * @returns the full name of the file that the program calls `filename`. Asked as
 *          the function is called, since nothing says which program is running
 *          once it waits for a file.
 * @throws ScamperError if it is outside of the program's folder (#340)
 */
export function fileOfProgram(filename: string): string {
  const file = resolveName(L.currentRun().folder, filename)
  if (file === null) {
    throw new L.ScamperError(
      'Runtime',
      `Cannot access ${MessageRenderer.render(filename)}: the file is outside of the program's folder`,
    )
  }
  return file
}

/**
 * Loads the program's file `filename` for a function that then waits for it. The
 * promise rejects if there is no such file.
 *
 * N.B., the filesystem is imported lazily, for the reason src/js/file/index.ts
 * gives. The host's own failures (a permission error, a file that is not text,
 * ...) are rewritten into a Scamper error: a raw "EACCES: permission denied" is
 * not something to put in front of a student, and the wording would differ
 * between Node and OPFS besides. A ScamperError from the host is passed through
 * untouched: it is already worded for a student and says something more specific.
 * @param read how to read it, by its full name
 */
export function readingFile<T>(
  filename: string,
  read: (fs: FS, file: string) => Promise<T>,
): () => Promise<T> {
  const file = fileOfProgram(filename)
  return async () => {
    const { getFS } = await import('../fs')
    const fs = getFS()
    if (!(await fs.fileExists(file))) {
      throw new L.ScamperError('Runtime', `File ${MessageRenderer.render(filename)} does not exist`)
    }
    try {
      return await read(fs, file)
    } catch (e) {
      if (e instanceof L.ScamperError) { throw e }
      throw new L.ScamperError('Runtime', `Could not read the file ${MessageRenderer.render(filename)}`)
    }
  }
}

/** As {@link readingFile}, for the text of the file. */
export function readingText(filename: string): () => Promise<string> {
  return readingFile(filename, (fs, file) => fs.loadFile(file))
}
