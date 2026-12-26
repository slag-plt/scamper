/**
 * The browser's own file storage, in memory, for tests of a page that runs in jsdom.
 * What only a real one can tell is in the browser tests (`test/fs/*.browser.test.ts`).
 */
class Directory {
  readonly kind = 'directory'
  private readonly entriesByName = new Map<string, Directory | File>()

  getDirectoryHandle(name: string, { create = false } = {}): Promise<Directory> {
    return this.find(name, create ? () => new Directory() : null, Directory)
  }

  getFileHandle(name: string, { create = false } = {}): Promise<File> {
    return this.find(name, create ? () => new File() : null, File)
  }

  removeEntry(name: string): Promise<void> {
    return this.entriesByName.delete(name) ? Promise.resolve() : missing(name)
  }

  // eslint-disable-next-line @typescript-eslint/require-await -- as the real one is
  async *entries() {
    yield* [...this.entriesByName]
  }

  private find<T extends Directory | File>(
    name: string,
    make: (() => T) | null,
    kind: new () => T,
  ): Promise<T> {
    if (make !== null && !this.entriesByName.has(name)) this.entriesByName.set(name, make())
    const found = this.entriesByName.get(name)
    return found instanceof kind ? Promise.resolve(found) : missing(name)
  }
}

class File {
  readonly kind = 'file'
  private contents = new Uint8Array()
  private lastModified = Date.now()

  getFile() {
    const { contents, lastModified } = this
    return Promise.resolve({
      lastModified,
      text: () => Promise.resolve(new TextDecoder().decode(contents)),
      arrayBuffer: () => Promise.resolve(contents.slice().buffer),
    })
  }

  createWritable() {
    return Promise.resolve({
      write: async (contents: Blob) => {
        this.contents = new Uint8Array(await contents.arrayBuffer())
        this.lastModified = Date.now()
      },
      close: () => Promise.resolve(),
    })
  }
}

function missing(name: string): Promise<never> {
  return Promise.reject(new DOMException(`There is no ${name}`, 'NotFoundError'))
}

/** Gives this page empty storage. */
export function installStorage(): void {
  const root = new Directory()
  Object.defineProperty(navigator, 'storage', {
    value: { getDirectory: () => Promise.resolve(root) },
    configurable: true,
  })
}

/** Takes it away again, as jsdom has none. */
export function uninstallStorage(): void {
  // @ts-expect-error -- jsdom has no `storage`; removing the stub restores that.
  delete navigator.storage
}
