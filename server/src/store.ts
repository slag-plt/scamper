import type { FileEntry } from '../../src/fs/fs'
import type { Access, Sharing } from '../../src/live/sharing'
import { Documents, type FileName } from './documents'
import { MemoryHistoryStore } from './history-store'
import { Shares } from './shares'
import {
  checksum,
  mayReplace,
  previewOf,
  type DocumentStore,
  type FileStore,
  type FoundFile,
  type ShareStore,
  type StoredDocument,
} from './stores'

/**
 * @param isLive whether its files can be edited live
 * @returns the storage of a server that keeps everything in memory
 */
export function memoryStores(isLive = false) {
  const history = new MemoryHistoryStore()
  const files = new MemoryFileStore(history)
  const documentStore = new MemoryDocumentStore(files)
  const documents = new Documents({ files, documents: documentStore, history }, isLive)
  const shareStore = new MemoryShareStore(files)
  const shares = new Shares(shareStore, documents)
  return { files, history, documentStore, documents, shareStore, shares }
}

interface StoredFile {
  id: string
  contents: Uint8Array
  document?: { id: string; state: Uint8Array }
  links: Map<Access, string>
  /** What each may do, by their id. The first to have joined is first. */
  members: Map<string, Access>
}

/**
 * Files in memory, per user.
 *
 * Used by the tests, which drive the real route layer against it, and by a
 * checkout with no database configured. `MariaDbFileStore` is the durable one.
 *
 * Async like its counterpart even though nothing here waits: the interface is
 * shaped by the database, and a synchronous variant would only let a caller
 * forget an `await` that matters in production.
 */
class MemoryFileStore implements FileStore {
  readonly users = new Map<string, Map<string, StoredFile>>()

  /** Stands in for the table's auto-increment column. */
  private nextId = 1

  constructor(private readonly history: MemoryHistoryStore) {}

  list(userId: string): Promise<FileEntry[]> {
    const files = this.users.get(userId) ?? new Map<string, StoredFile>()
    const entries = [...files.entries()].map(([name, { contents }]) => ({
      name,
      preview: previewOf(name, contents),
      isDirectory: false,
    }))

    return Promise.resolve(entries.sort((a, b) => a.name.localeCompare(b.name)))
  }

  read(userId: string, name: string): Promise<Uint8Array | undefined> {
    return Promise.resolve(this.users.get(userId)?.get(name)?.contents)
  }

  write(
    userId: string,
    name: string,
    bytes: Uint8Array,
    expected?: string,
  ): Promise<boolean> {
    const files = this.filesOf(userId)
    const file = files.get(name)
    if (expected !== undefined && !mayReplace(file?.contents, expected)) {
      return Promise.resolve(false)
    }
    if (file === undefined) {
      const id = String(this.nextId++)
      files.set(name, { id, contents: bytes, links: new Map(), members: new Map() })
    } else {
      file.contents = bytes
    }
    return Promise.resolve(true)
  }

  remove(userId: string, name: string, now: Date): Promise<boolean> {
    if (!this.filesOf(userId).delete(name)) return Promise.resolve(false)
    this.history.markDeleted(userId, name, now)
    return Promise.resolve(true)
  }

  rename(userId: string, from: string, to: string): Promise<boolean> {
    const files = this.filesOf(userId)
    const file = files.get(from)
    // Nor onto itself, as in the database.
    if (file === undefined || from === to) return Promise.resolve(false)

    files.delete(from)
    files.set(to, file)
    this.history.rename(userId, from, to)
    return Promise.resolve(true)
  }

  /** @returns every file there is, with whose it is */
  *all(): Generator<FileName & { file: StoredFile }> {
    for (const [owner, files] of this.users) {
      for (const [name, file] of files) yield { owner, name, file }
    }
  }

  /** @returns `userId`'s files, creating the namespace on first write. */
  private filesOf(userId: string): Map<string, StoredFile> {
    let files = this.users.get(userId)
    if (files === undefined) {
      files = new Map<string, StoredFile>()
      this.users.set(userId, files)
    }
    return files
  }
}

/** The documents of files in memory, each kept with its file. */
class MemoryDocumentStore implements DocumentStore {
  constructor(private readonly files: MemoryFileStore) {}

  idOf(userId: string, name: string): Promise<string | undefined> {
    return Promise.resolve(this.files.users.get(userId)?.get(name)?.document?.id)
  }

  ownerOf(id: string): Promise<string | undefined> {
    return Promise.resolve(this.find(id)?.owner)
  }

  read(id: string): Promise<StoredDocument | undefined> {
    const found = this.find(id)
    return Promise.resolve(
      found && {
        owner: found.owner,
        name: found.name,
        contents: found.file.contents,
        state: found.state,
      },
    )
  }

  create(
    userId: string,
    name: string,
    id: string,
    state: Uint8Array,
  ): Promise<string | undefined> {
    const file = this.files.users.get(userId)?.get(name)
    if (file !== undefined) file.document ??= { id, state }
    return this.idOf(userId, name)
  }

  save(
    id: string,
    contents: Uint8Array,
    state: Uint8Array,
    expected: string,
  ): Promise<boolean> {
    const file = this.find(id)?.file
    if (file === undefined || checksum(file.contents) !== expected) {
      return Promise.resolve(false)
    }
    file.contents = contents
    file.document = { id, state }
    return Promise.resolve(true)
  }

  drop(id: string): Promise<void> {
    delete this.find(id)?.file.document
    return Promise.resolve()
  }

  private find(id: string) {
    for (const { owner, name, file } of this.files.all()) {
      if (file.document?.id === id) return { owner, name, file, state: file.document.state }
    }
    return undefined
  }
}

/** Who may open the files in memory, each kept with its file. Users are called by id. */
class MemoryShareStore implements ShareStore {
  constructor(private readonly files: MemoryFileStore) {}

  sharingOf(file: FileName): Promise<Sharing | undefined> {
    const found = this.get(file)
    return Promise.resolve(
      found && {
        links: Object.fromEntries(found.links),
        members: [...found.members].map(([id, access]) => ({ id, name: id, access })),
      },
    )
  }

  addLink(file: FileName, access: Access, token: string): Promise<void> {
    const links = this.get(file)?.links
    if (links?.has(access) === false) links.set(access, token)
    return Promise.resolve()
  }

  removeLink(file: FileName, access: Access): Promise<void> {
    this.get(file)?.links.delete(access)
    return Promise.resolve()
  }

  remove(file: FileName, userId?: string): Promise<void> {
    const found = this.get(file)
    found?.links.clear()
    if (userId === undefined) found?.members.clear()
    else found?.members.delete(userId)
    return Promise.resolve()
  }

  linked(token: string): Promise<(FileName & { id: string }) | undefined> {
    const link = this.follow(token)
    return Promise.resolve(link && { id: link.file.id, owner: link.owner, name: link.name })
  }

  join(userId: string, token: string): Promise<void> {
    const link = this.follow(token)
    if (link !== undefined && link.file.members.get(userId) !== 'edit') {
      link.file.members.set(userId, link.access)
    }
    return Promise.resolve()
  }

  leave(userId: string, id: string): Promise<void> {
    for (const { file } of this.files.all()) {
      if (file.id === id) file.members.delete(userId)
    }
    return Promise.resolve()
  }

  sharedWith(userId: string): Promise<FoundFile[]> {
    const found = [...this.files.all()].flatMap(({ owner, name, file: { id, members } }) => {
      const access = members.get(userId)
      return access === undefined ? [] : [{ id, name, owner, ownerName: owner, access }]
    })
    return Promise.resolve(found.sort((a, b) => a.name.localeCompare(b.name)))
  }

  async find(userId: string, id: string): Promise<FoundFile | undefined> {
    return (await this.sharedWith(userId)).find((file) => file.id === id)
  }

  accessTo(userId: string, docId: string): Promise<Access | undefined> {
    for (const { owner, file } of this.files.all()) {
      if (file.document?.id !== docId) continue
      return Promise.resolve(owner === userId ? 'edit' : file.members.get(userId))
    }
    return Promise.resolve(undefined)
  }

  private get({ owner, name }: FileName): StoredFile | undefined {
    return this.files.users.get(owner)?.get(name)
  }

  /** @returns the file that a link is to, and what it lets one do */
  private follow(token: string) {
    for (const found of this.files.all()) {
      for (const [access, each] of found.file.links) {
        if (each === token) return { ...found, access }
      }
    }
    return undefined
  }
}
