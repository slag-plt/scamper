import type * as FS from '../../fs'
import { FileChangedError } from '../../fs/fs'
import type { OpenFile } from '../../live/open-file'
import { normalise } from '../../live/text'
import { UnsavedEditsError } from './file-session'

/**
 * `storage`, except that the open file is read and written in the editor. So a
 * program works with what the student sees, and what it writes shows at once.
 *
 * It is for everyone but the open file itself: that would find its own text here,
 * and never save it.
 * @param openFile asked for each time, since another one may be open by then
 * @param edit replaces the open file's text
 */
export function withOpenFile(
  storage: FS.t,
  openFile: () => OpenFile | null,
  edit: (contents: string) => void,
): FS.t {
  /** @returns the open file if that is `filename`, and not just for looking at */
  const openAs = (filename: string) => {
    const file = openFile()
    return file?.name === filename && file.access === 'edit' ? file : null
  }

  return {
    getFileList: () => storage.getFileList(),

    fileExists: (filename) =>
      openAs(filename) === null ? storage.fileExists(filename) : Promise.resolve(true),

    loadFile(filename) {
      const file = openAs(filename)
      return file === null
        ? storage.loadFile(filename)
        : Promise.resolve(file.text.toString())
    },

    async saveFile(filename, contents, expected) {
      const file = openAs(filename)
      if (file === null) {
        await storage.saveFile(filename, contents, expected)
        // Or one that is only shown would go on showing what it was.
        const shown = openFile()
        if (shown?.name === filename) await shown.refresh().catch(() => undefined)
        return
      }
      if (expected !== undefined && file.text.toString() !== normalise(expected)) {
        throw new FileChangedError()
      }
      edit(contents)
      if (!(await file.settled())) throw new UnsavedEditsError()
    },

    loadBytes(filename) {
      const file = openAs(filename)
      return file === null
        ? storage.loadBytes(filename)
        : Promise.resolve(new TextEncoder().encode(file.text.toString()))
    },

    // Never what is in an editor, but pictures, and copies under a new name.
    saveBytes: (filename, bytes, expected) => storage.saveBytes(filename, bytes, expected),

    // These two are for the `FileSession`, which closes the file or renames it too.
    deleteFile: (filename) => storage.deleteFile(filename),
    renameFile: (from, to) => storage.renameFile(from, to),
  }
}
