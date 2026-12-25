import type * as FS from '../../fs'
import { FileChangedError, fingerprint, type Bytes } from '../../fs/fs'
import { normalise } from '../../live/text'
import { uniqueName } from './unique-name'

function sameBytes(a: Bytes, b: Bytes): boolean {
  return a.length === b.length && a.every((byte, i) => byte === b[i])
}

/**
 * Saves a file on the server, or a copy of it if its name has something else in
 * it, which would be lost (#884). The server checks that with each save, since a
 * file can change at any moment.
 *
 * @param ours fingerprints of the text that may be replaced, since it is from here
 * @param expected what the file most likely has in it, which may be replaced too, as
 *        may nothing at all
 * @returns the name of the file that has `contents` in it. It may have had them
 *          already, from a save whose reply was lost.
 */
export async function saveKeepingBoth(
  fs: FS.t,
  filename: string,
  contents: string | Bytes,
  ours: ReadonlySet<string> = new Set(),
  expected = '',
): Promise<string> {
  const bytes =
    typeof contents === 'string' ? new TextEncoder().encode(contents) : contents
  const taken = new Set<string>()
  let name = filename
  for (;;) {
    try {
      if (typeof contents === 'string') await fs.saveFile(name, contents, expected)
      else await fs.saveBytes(name, contents, expected)
      return name
    } catch (e) {
      if (!(e instanceof FileChangedError)) throw e
    }
    const found = await fs.loadBytes(name)
    if (sameBytes(found, bytes)) return name
    const text = new TextDecoder().decode(found)
    // An open file has the line breaks of its text changed.
    const isOurs = normalise(text) === normalise(expected) ||
      [text, normalise(text)].some((t) => ours.has(fingerprint(t)))
    if (name === filename && isOurs) {
      expected = text
    } else {
      taken.add(name)
      name = uniqueName(filename, taken)
      expected = ''
    }
  }
}
