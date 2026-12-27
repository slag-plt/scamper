import { fileOfHistory } from '../history/flat-file'
import {
  isBinaryName,
  isHiddenName,
  refuseBinary,
  refuseNameClash,
  type Bytes,
  type FS,
  type FileEntry,
} from './fs'
import { fromStoredName, toStoredName } from './opfs-names'
import { opfsWriter } from './opfs-writer'

/** The suffix Chromium gives the swap file backing an open writable. */
const SWAP_SUFFIX = '.crswap'

/**
 * Raised where the browser gives a page no files of its own (#915): in some private
 * windows, if a setting forbids it, and on a page that is not secure. Browsers differ in
 * how they put that, so the message is one for students, and `cause` has theirs.
 */
export class NoStorageError extends Error {
  constructor(cause: unknown) {
    super(
      'Scamper cannot keep files in this browser, as in some private windows. Please open ' +
      'it in an ordinary window or in another browser.',
      { cause },
    )
    this.name = 'NoStorageError'
  }
}

/** @returns the directory that has everything, which the browser keeps for this site */
async function openRoot(): Promise<FileSystemDirectoryHandle> {
  try {
    return await navigator.storage.getDirectory()
  } catch (e) {
    throw new NoStorageError(e)
  }
}

/**
 * A wrapper around the OPFS API that simplifies access to files with a
 * higher-level API.
 */
export class OPFSFileSystem implements FS {
  private constructor(
    /** The directory that has the files, and the way there from the root of the storage. */
    private readonly dir: FileSystemDirectoryHandle,
    private readonly path: readonly string[],
  ) {}

  /**
   * @param path the way to the directory that has the files, from the root of the storage
   * @param options.create whether to make directories that are not there. Otherwise this
   *        fails with a `NotFoundError`.
   * @returns a new file system instance for accessing the OPFS
   * @throws NoStorageError if this browser has none for us
   */
  static async create(
    path: readonly string[] = [],
    options: { create?: boolean } = {},
  ): Promise<OPFSFileSystem> {
    let dir = await openRoot()
    for (const name of path) dir = await dir.getDirectoryHandle(name, options)
    return new OPFSFileSystem(dir, path)
  }

  /** @returns the handle of the file `filename`, assumed to exist */
  private handleOf(filename: string): Promise<FileSystemFileHandle> {
    return this.dir.getFileHandle(toStoredName(filename))
  }

  /** @returns the handle of the file `filename`, which is made if there is none */
  private async handleToWrite(filename: string): Promise<FileSystemFileHandle> {
    if (!(await this.fileExists(filename))) {
      const names: string[] = []
      for await (const [name] of this.entries()) {
        // The history of a deleted file does not take up a name.
        if (fileOfHistory(name) === null) names.push(name)
      }
      refuseNameClash(filename, names)
    }
    return this.dir.getFileHandle(toStoredName(filename), { create: true })
  }

  /** @returns what is stored, by name and in no order */
  private async *entries(): AsyncIterable<[string, FileSystemHandle]> {
    // N.B., this.dir doesn't have an entries field according to the type
    // checker... but it does! Declaring its shape here keeps the loop below
    // typed rather than spreading `any` through it.
    // https://developer.mozilla.org/en-US/docs/Web/API/FileSystemDirectoryHandle/entries
    const dir = this.dir as unknown as {
      entries: () => AsyncIterable<[string, FileSystemHandle]>
    }

    for await (const [stored, handle] of dir.entries()) {
      // Chromium implements createWritable() with a sibling `<name>.crswap`
      // file, which a listing sees while a write is in flight -- and which a
      // tab that died mid-save leaves behind for good. It is an artifact of
      // this backend, not a file anything above should ever be shown: without
      // this, one turns up in the file drawer and in an export of "all your
      // files", where reading it can also fail as it vanishes underneath.
      if (!stored.endsWith(SWAP_SUFFIX)) yield [fromStoredName(stored), handle]
    }
  }

  /** @return the list of files in the file system */
  async getFileList(): Promise<FileEntry[]> {
    const fileEntries: FileEntry[] = []

    for await (const [name, handle] of this.entries()) {
      const isDirectory = handle.kind === 'directory'
      let preview: string | null = null

      // A preview costs a full read of the file. Internal files are not worth
      // that: a per-file history holds every saved version of its file, so
      // previewing one would drag the lot into a listing that shows a line of
      // it at most. (The drawer can now show dotted names -- see #178 -- it
      // just does not preview them.)
      if (!isDirectory && !isHiddenName(name) && !isBinaryName(name)) {
        try {
          preview = await this.getFilePreview(handle as FileSystemFileHandle)
        } catch {
          preview = null
        }
      }

      fileEntries.push({ name, preview, isDirectory })
    }

    return fileEntries.sort((a, b) => {
      if (a.isDirectory && !b.isDirectory) return -1
      if (!a.isDirectory && b.isDirectory) return 1
      return a.name.localeCompare(b.name)
    })
  }

  /** @return a preview (prefix) of the file denoted by the given handle */
  private async getFilePreview(fileHandle: FileSystemFileHandle): Promise<string> {
    try {
      const file = await fileHandle.getFile()
      const text = await file.text()
      return text.split('\n').slice(0, 5).join('\n')
    } catch (e) {
      throw new Error('Failed to get file preview', { cause: e })
    }
  }

  /** @return true iff the given file exists */
  async fileExists(filename: string): Promise<boolean> {
    // N.B., a direct lookup rather than a scan of getFileList(), which reads
    // every file there to build its previews. This runs on hot paths --
    // module resolution, import steps, and the `file-exists?` primitive a
    // student can call in a loop -- so it has to stay O(1) in the file count.
    try {
      await this.handleOf(filename)
      return true
    } catch {
      return false
    }
  }

  /** @return the contents of the given file, assumed to exist */
  async loadFile (filename: string): Promise<string> {
    refuseBinary(filename)
    const handle = await this.handleOf(filename)
    const file = await handle.getFile()
    return await file.text()
  }

  /** Saves `contents` to the given file, creating it if it doesn't already exist */
  async saveFile (filename: string, contents: string): Promise<void> {
    refuseBinary(filename)
    await this.write(filename, new TextEncoder().encode(contents))
  }

  /** @return the bytes of the given file, assumed to exist */
  async loadBytes (filename: string): Promise<Bytes> {
    const handle = await this.handleOf(filename)
    const file = await handle.getFile()
    return new Uint8Array(await file.arrayBuffer())
  }

  /** Saves `bytes` to the given file, creating it if it doesn't already exist */
  async saveBytes (filename: string, bytes: Bytes): Promise<void> {
    await this.write(filename, bytes)
  }

  /**
   * Writes `bytes` to `filename`, creating the file if it doesn't exist.
   *
   * Two ways, because Safari has no `createWritable` before version 26 (#429)
   * and every save died on it: the writable stream where there is one, and
   * otherwise a worker holding a sync access handle, which is the only write
   * those browsers offer. The feature test is on the handle rather than the
   * user agent, so a Safari that has caught up takes the ordinary path.
   */
  private async write (filename: string, bytes: Bytes): Promise<void> {
    const handle = await this.handleToWrite(filename)
    // The types describe a browser that has createWritable; the browsers this
    // fallback exists for do not, so the question is a real one. Asked of the
    // handle rather than of `FileSystemFileHandle.prototype` so that a test
    // double is taken at its word: the cost is the handle opened just above,
    // which the worker opens again -- the same file, and creating it is what
    // both were going to do anyway.
    if (typeof handle.createWritable !== 'function') {
      return opfsWriter.write(filename, bytes, this.path)
    }
    const stream = await handle.createWritable()
    // Wrapped in a Blob because the stream only accepts a view over a
    // non-shared ArrayBuffer, which a plain Uint8Array is not guaranteed to be.
    await stream.write(new Blob([bytes]))
    await stream.close()
  }

  async deleteFile (filename: string): Promise<void> {
    await this.dir.removeEntry(toStoredName(filename))
  }

  /** @returns the names of the directories. No folder of the user's is one (#570). */
  async getDirectories(): Promise<string[]> {
    const names: string[] = []
    for await (const [name, { kind }] of this.entries()) {
      if (kind === 'directory') names.push(name)
    }
    return names
  }

  /** Deletes a directory with all that is in it. */
  async deleteDirectory (name: string): Promise<void> {
    await this.dir.removeEntry(name, { recursive: true })
  }

  /** @returns when each file was last saved, by its name and without reading any */
  async lastSaved(): Promise<Map<string, Date>> {
    const times = new Map<string, Date>()
    for await (const [name, handle] of this.entries()) {
      if (handle.kind !== 'file') continue
      const { lastModified } = await (handle as FileSystemFileHandle).getFile()
      times.set(name, new Date(lastModified))
    }
    return times
  }

  /**
   * Renames the `from` file to the `to`.
   *
   * Copies bytes rather than text: OPFS has no rename, so this is a copy and a
   * delete, and routing it through `loadFile` would have destroyed any file
   * that is not UTF-8 (#385).
   */
  async renameFile (from: string, to: string): Promise<void> {
    const bytes = await this.loadBytes(from)
    if (await this.fileExists(to)) {
      await this.deleteFile(to)
    }
    try {
      await this.saveBytes(to, bytes)
    } catch (e) {
      // Without room for it an empty file is left, in the way of the next try.
      await this.deleteFile(to).catch(() => undefined)
      throw e
    }
    await this.deleteFile(from)
  }
}

export default OPFSFileSystem