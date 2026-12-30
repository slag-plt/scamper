import {
  FileChangedError,
  NoRoomError,
  fingerprint,
  refuseBinary,
  refuseNameClash,
  type Bytes,
  type FS,
  type FileEntry,
} from './fs'
import { NotSignedInError } from './session'
import { fetchServer } from './unreachable'

/**
 * A file system backed by the Scamper file server, for a user who is logged
 * in. The logged-out default stays OPFS -- see `src/fs/index.ts`.
 *
 * The one thing to understand before changing this class is that `fileExists`
 * cannot make a request. `src/fs/opfs.ts` documents it as a hot path: module
 * resolution, import steps, and the `file-exists?` primitive a student can call
 * in a loop all run through it. A round trip per call would turn a loop over
 * a handful of files into a visibly slow program. So the file *names* are
 * cached, and only the operations a person triggers -- opening the file drawer,
 * saving, deleting -- go to the network.
 *
 * The cache tracks this tab's own writes. A change made elsewhere shows up at the
 * next `getFileList()`, which the IDE asks for when the server says that there was
 * one, and when its window gets the focus.
 */
export class ServerFileSystem implements FS {
  /** The project's address (see `projectUrl`), without a trailing slash. */
  private readonly baseUrl: string

  /** Names of every file on the server, or null while the cache is cold. */
  private names: Set<string> | null = null

  /** The in-flight listing request, so a cold cache is only ever filled once. */
  private pending: Promise<FileEntry[]> | null = null

  /**
   * For each listing on its way, what was done here since it was asked for: names, and
   * whether they are there. It can be from before that.
   */
  private readonly since = new Set<Map<string, boolean>>()

  private constructor(baseUrl: string) {
    this.baseUrl = baseUrl.replace(/\/+$/, '')
  }

  /**
   * @param baseUrl the address of the project, as `projectUrl` has it
   * @returns a file system that reads and writes the given server
   */
  static create(baseUrl: string): ServerFileSystem {
    return new ServerFileSystem(baseUrl)
  }

  /**
   * Performs a request against the file server, failing loudly on any non-2xx
   * reply so a caller never mistakes an error page for file contents.
   * @param path the path below the project's address, e.g. `fs/files`
   * @param body a value to send as a request body, if any. Bytes are sent as
   *             they are; anything else is sent as JSON.
   * @param expected the text the file at `path` has to hold for this to go ahead
   */
  private async request(
    method: string,
    path: string,
    body?: unknown,
    expected?: string,
  ): Promise<Response> {
    // A file's contents travel as bytes and everything else as JSON. Text is
    // bytes that happen to be UTF-8, so the file routes need no second shape
    // and nothing here has to know which kind of file it is carrying (#385).
    //
    // `ArrayBuffer.isView` rather than `instanceof Uint8Array`, which compares
    // prototypes and so answers false for a view made in another realm -- what
    // a jsdom `TextEncoder` hands back. The brand check holds either way.
    const isBytes = ArrayBuffer.isView(body)
    const response = await fetchServer(`${this.baseUrl}/${path}`, {
      method,
      // The session cookie has to ride along. Same-origin in every deployment
      // this supports, so this is belt and braces rather than the load-bearing
      // part -- but omitting it would break the moment anything is proxied
      // differently, and the failure would look like "not signed in".
      credentials: 'include',
      headers: {
        ...(body === undefined
          ? {}
          : {
              'Content-Type': isBytes
                ? 'application/octet-stream'
                : 'application/json',
            }),
        ...(expected === undefined
          ? {}
          : { 'If-Match': `"${fingerprint(expected)}"` }),
      },
      body:
        body === undefined
          ? undefined
          : isBytes
            ? (body as BodyInit)
            : JSON.stringify(body),
    })

    if (response.status === 401) {
      // Not a fault: the session lapsed, or was never there. The caller shows
      // the sign-in prompt rather than an error.
      throw new NotSignedInError()
    }

    // Not a fault either: the save was refused to keep someone else's (#884).
    if (response.status === 412) throw new FileChangedError()

    // Said to a student as it is, such as about a photo they upload.
    if (response.status === 413) {
      const said = (await response.json().catch(() => ({}))) as { error?: string }
      throw new NoRoomError(said.error ?? 'The file is too large for the server.')
    }

    if (!response.ok) {
      throw new Error(
        `File server ${method} ${path} failed: ${response.status.toString()} ${response.statusText}`,
      )
    }

    return response
  }

  /**
   * Fetches the listing from the server and refreshes the name cache from it.
   * @returns the entries the server reports
   */
  private async fetchFileList(): Promise<FileEntry[]> {
    const since = new Map<string, boolean>()
    this.since.add(since)
    try {
      const response = await this.request('GET', 'fs/files')
      const files = readFileEntries(await response.json())
      const names = new Set(files.map((file) => file.name))
      for (const [name, isThere] of since) {
        if (isThere) names.add(name)
        else names.delete(name)
      }
      this.names = names
      return files
    } finally {
      this.since.delete(since)
    }
  }

  /** Notes in the cache whether there is a file `name`, after it changed here. */
  private note(name: string, isThere: boolean): void {
    if (isThere) this.names?.add(name)
    else this.names?.delete(name)
    for (const changes of this.since) changes.set(name, isThere)
  }

  /** @returns the list of files held for this user on the server */
  async getFileList(): Promise<FileEntry[]> {
    // Always fresh: a person opening the file drawer is asking to see the
    // current state, and it is not a hot path.
    return await this.fetchFileList()
  }

  /** @returns true iff the given file exists, answered from cache when warm */
  async fileExists(filename: string): Promise<boolean> {
    if (this.names === null) {
      // Several cold lookups can be outstanding at once -- a program importing
      // three modules at once, say -- and they should cost one request, not
      // three. Whoever arrives first starts it; the rest wait on the same one.
      this.pending ??= this.fetchFileList().finally(() => {
        this.pending = null
      })
      await this.pending
    }

    return this.names?.has(filename) ?? false
  }

  /** @returns the contents of the given file, assumed to exist */
  async loadFile(filename: string): Promise<string> {
    refuseBinary(filename)
    return new TextDecoder().decode(await this.loadBytes(filename))
  }

  /** Saves `contents` to the given file, creating it if it does not exist */
  async saveFile(
    filename: string,
    contents: string,
    expected?: string,
  ): Promise<void> {
    refuseBinary(filename)
    await this.write(filename, new TextEncoder().encode(contents), expected)
  }

  /** @returns the bytes of the given file, assumed to exist */
  async loadBytes(filename: string): Promise<Bytes> {
    const response = await this.request('GET', `fs/files/${encode(filename)}`)
    return new Uint8Array(await response.arrayBuffer())
  }

  /** Saves `bytes` to the given file, creating it if it does not exist */
  async saveBytes(
    filename: string,
    bytes: Bytes,
    expected?: string,
  ): Promise<void> {
    await this.write(filename, bytes, expected)
  }

  /** Sends `bytes` as the whole of the given file. See `FS.saveFile`. */
  private async write(
    filename: string,
    bytes: Bytes,
    expected?: string,
  ): Promise<void> {
    if (this.names?.has(filename) === false) refuseNameClash(filename, this.names)
    await this.request('PUT', `fs/files/${encode(filename)}`, bytes, expected)
    // Keep the cache consistent with our own writes, so a program that creates
    // a file and immediately asks whether it exists gets the right answer.
    this.note(filename, true)
  }

  /** Deletes the given file */
  async deleteFile(filename: string): Promise<void> {
    await this.request('DELETE', `fs/files/${encode(filename)}`)
    this.note(filename, false)
  }

  /** Renames `from` to `to`, overwriting `to` if it already exists */
  async renameFile(from: string, to: string): Promise<void> {
    // One request rather than a copy-then-delete pair, so an interruption
    // cannot leave the user with two copies or none.
    await this.request('POST', 'fs/rename', { from, to })
    this.note(from, false)
    this.note(to, true)
  }
}

/** Escapes a filename for use as a single path segment. */
function encode(filename: string): string {
  return encodeURIComponent(filename)
}

/**
 * Validates a listing reply rather than trusting its shape, so a proxy's error
 * page or an older server surfaces as a clear failure here instead of as
 * undefined names somewhere downstream.
 * @param body the parsed reply from the listing endpoint
 * @returns the entries it holds
 */
function readFileEntries(body: unknown): FileEntry[] {
  const files =
    typeof body === 'object' && body !== null
      ? (body as { files: unknown }).files
      : undefined

  if (!Array.isArray(files)) {
    throw new Error('File server returned a malformed file listing')
  }

  return files.map((entry: unknown) => {
    if (
      typeof entry !== 'object' ||
      entry === null ||
      typeof (entry as { name: unknown }).name !== 'string'
    ) {
      throw new Error('File server returned a malformed file entry')
    }

    const { name, preview, isDirectory } = entry as {
      name: string
      preview: unknown
      isDirectory: unknown
    }

    return {
      name,
      preview: typeof preview === 'string' ? preview : null,
      isDirectory: isDirectory === true,
    }
  })
}

export default ServerFileSystem
