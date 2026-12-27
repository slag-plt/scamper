import { fileOfHistory } from '../history/flat-file'
import {
  isBinaryName,
  isHiddenName,
  previewOf,
  refuseBinary,
  refuseNameClash,
  type Bytes,
  type FileEntry,
  type FS,
} from './fs'

/**
 * Files that are only in this page, and gone once the page is. For whoever works in a
 * window whose browser keeps none (#915).
 */
export class MemoryFileSystem implements FS {
  private readonly files = new Map<string, Bytes>()

  getFileList(): Promise<FileEntry[]> {
    const entries = [...this.files].map(([name, bytes]) => ({
      name,
      preview: isHiddenName(name) || isBinaryName(name)
        ? null
        : previewOf(new TextDecoder().decode(bytes)),
      isDirectory: false,
    }))
    return Promise.resolve(entries.sort((a, b) => a.name.localeCompare(b.name)))
  }

  fileExists(filename: string): Promise<boolean> {
    return Promise.resolve(this.files.has(filename))
  }

  async loadFile(filename: string): Promise<string> {
    refuseBinary(filename)
    return new TextDecoder().decode(await this.loadBytes(filename))
  }

  loadBytes(filename: string): Promise<Bytes> {
    const bytes = this.files.get(filename)
    return bytes === undefined
      ? Promise.reject(new Error(`No such file: ${filename}`))
      : Promise.resolve(bytes.slice())
  }

  async saveFile(filename: string, contents: string): Promise<void> {
    refuseBinary(filename)
    await this.saveBytes(filename, new TextEncoder().encode(contents))
  }

  // eslint-disable-next-line @typescript-eslint/require-await -- so that a refusal rejects
  async saveBytes(filename: string, bytes: Bytes): Promise<void> {
    if (!this.files.has(filename)) {
      // The history of a deleted file does not take up a name.
      const names = [...this.files.keys()].filter((name) => fileOfHistory(name) === null)
      refuseNameClash(filename, names)
    }
    this.files.set(filename, bytes.slice())
  }

  deleteFile(filename: string): Promise<void> {
    this.files.delete(filename)
    return Promise.resolve()
  }

  async renameFile(from: string, to: string): Promise<void> {
    await this.saveBytes(to, await this.loadBytes(from))
    this.files.delete(from)
  }
}
