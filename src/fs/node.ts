import fs from 'node:fs/promises'
import path from 'node:path'
import { ScamperError } from '../lpm/error'
import MessageRenderer from '../lpm/renderers/message'
import { isBinaryName, isHiddenName, refuseBinary, type Bytes, type FS, type FileEntry } from './fs'

/**
 * An implementation of FS backed by Node's `fs` module, rooted at a
 * particular directory on the local file system.
 */
export class NodeFileSystem implements FS {
  private root: string

  private constructor(root: string) {
    this.root = root
  }

  /**
   * @param root the directory to root this file system at, created if it
   *             doesn't already exist
   * @returns a new file system instance for accessing files under `root`
   */
  static async create(root: string): Promise<NodeFileSystem> {
    await fs.mkdir(root, { recursive: true })
    return new NodeFileSystem(path.resolve(root))
  }

  /**
   * @return the path to `filename` within this file system's root
   * @throws ScamperError if `filename` names something outside that root
   *
   * N.B., the containment check lives here rather than in the `file` library so
   * that every consumer -- the library, `with-file`, file imports -- is covered
   * at once (#340). A program may only reach files in the directory it was run
   * from; both an escaping relative name ("../x") and an absolute one are
   * refused. The check is on the name, not the file: a symlink already inside
   * the root can still point out of it, but Scamper has no way to create one.
   */
  private resolve(filename: string): string {
    const target = path.resolve(this.root, filename)
    if (target !== this.root && !target.startsWith(this.root + path.sep)) {
      throw new ScamperError(
        'Runtime',
        `Cannot access ${MessageRenderer.render(filename)}: the file is outside of the program's folder`,
      )
    }
    return target
  }

  /**
   * Makes the folder that `filename` is in, if there is none.
   * @returns the path to `filename`
   */
  private async makeFolderOf(filename: string): Promise<string> {
    const target = this.resolve(filename)
    await fs.mkdir(path.dirname(target), { recursive: true })
    return target
  }

  /** @return the list of files under the root, and of the directories */
  async getFileList(): Promise<FileEntry[]> {
    const entries = await fs.readdir(this.root, { withFileTypes: true, recursive: true })
    const fileEntries: FileEntry[] = []

    for (const entry of entries) {
      const name = path
        .relative(this.root, path.join(entry.parentPath, entry.name))
        .replaceAll(path.sep, '/')
      const isDirectory = entry.isDirectory()
      let preview: string | null = null

      // A preview costs a full read of the file, and an internal one is not
      // worth it: a per-file history holds every saved version of its file.
      // (The drawer can now show dotted names -- see #178 -- it just does not
      // preview them.)
      if (!isDirectory && !isHiddenName(name) && !isBinaryName(name)) {
        try {
          preview = await this.getFilePreview(name)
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

  /** @return a preview (prefix) of the given file */
  private async getFilePreview(filename: string): Promise<string> {
    try {
      const text = await fs.readFile(this.resolve(filename), 'utf-8')
      return text.split('\n').slice(0, 5).join('\n')
    } catch (e) {
      throw new ScamperError('Runtime', `Failed to get file preview: ${String(e)}`)
    }
  }

  /** @return true iff the given file exists */
  async fileExists(filename: string): Promise<boolean> {
    // N.B., resolve() is called outside the try: a name we refuse to service is
    // an error, not a #f. Only the stat() failure means "no such file".
    const target = this.resolve(filename)
    try {
      return (await fs.stat(target)).isFile()
    } catch {
      return false
    }
  }

  /** @return the contents of the given file, assumed to exist */
  async loadFile(filename: string): Promise<string> {
    refuseBinary(filename)
    return await fs.readFile(this.resolve(filename), 'utf-8')
  }

  /** Saves `contents` to the given file, creating it if it doesn't already exist */
  async saveFile(filename: string, contents: string): Promise<void> {
    refuseBinary(filename)
    await fs.writeFile(await this.makeFolderOf(filename), contents, 'utf-8')
  }

  /** @return the bytes of the given file, assumed to exist */
  async loadBytes(filename: string): Promise<Bytes> {
    // Node hands back a Buffer, which *is* a Uint8Array but over a pooled
    // buffer that may be larger than the file. Copying its bytes out keeps the
    // promise the return type makes.
    const buffer = await fs.readFile(this.resolve(filename))
    return new Uint8Array(buffer)
  }

  /** Saves `bytes` to the given file, creating it if it doesn't already exist */
  async saveBytes(filename: string, bytes: Bytes): Promise<void> {
    await fs.writeFile(await this.makeFolderOf(filename), bytes)
  }

  async deleteFile(filename: string): Promise<void> {
    await fs.unlink(this.resolve(filename))
  }

  /** Renames the `from` file to the `to`, overwriting `to` if it exists. */
  async renameFile(from: string, to: string): Promise<void> {
    await fs.rename(this.resolve(from), await this.makeFolderOf(to))
  }
}

export default NodeFileSystem
