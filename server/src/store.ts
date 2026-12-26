import type { FileEntry } from '../../src/fs/fs'
import { Documents } from './documents'
import { MemoryHistoryStore } from './history-store'
import {
  checksum,
  mayReplace,
  previewOf,
  type DocumentStore,
  type FileStore,
  type Projects,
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
  return { projects: new MemoryProjects(), files, history, documentStore, documents }
}

class MemoryProjects implements Projects {
  /** An id that tells whose it is, but is not that of the account. */
  scratchOf(userId: string): Promise<string> {
    return Promise.resolve(`scratch-of-${userId}`)
  }
}

interface StoredFile {
  contents: Uint8Array
  document?: { id: string; state: Uint8Array }
}

/**
 * Files in memory, per project.
 *
 * Used by the tests, which drive the real route layer against it, and by a
 * checkout with no database configured. `MariaDbFileStore` is the durable one.
 *
 * Async like its counterpart even though nothing here waits: the interface is
 * shaped by the database, and a synchronous variant would only let a caller
 * forget an `await` that matters in production.
 */
class MemoryFileStore implements FileStore {
  readonly projects = new Map<string, Map<string, StoredFile>>()

  constructor(private readonly history: MemoryHistoryStore) {}

  list(projectId: string): Promise<FileEntry[]> {
    const files = this.projects.get(projectId) ?? new Map<string, StoredFile>()
    const entries = [...files.entries()].map(([name, { contents }]) => ({
      name,
      preview: previewOf(name, contents),
      isDirectory: false,
    }))

    return Promise.resolve(entries.sort((a, b) => a.name.localeCompare(b.name)))
  }

  read(projectId: string, name: string): Promise<Uint8Array | undefined> {
    return Promise.resolve(this.projects.get(projectId)?.get(name)?.contents)
  }

  write(
    projectId: string,
    name: string,
    bytes: Uint8Array,
    expected?: string,
  ): Promise<boolean> {
    const files = this.filesOf(projectId)
    const file = files.get(name)
    if (expected !== undefined && !mayReplace(file?.contents, expected)) {
      return Promise.resolve(false)
    }
    files.set(name, { ...file, contents: bytes })
    return Promise.resolve(true)
  }

  remove(projectId: string, name: string, now: Date): Promise<boolean> {
    if (!this.filesOf(projectId).delete(name)) return Promise.resolve(false)
    this.history.markDeleted(projectId, name, now)
    return Promise.resolve(true)
  }

  rename(projectId: string, from: string, to: string): Promise<boolean> {
    const files = this.filesOf(projectId)
    const file = files.get(from)
    // Nor onto itself, as in the database.
    if (file === undefined || from === to) return Promise.resolve(false)

    files.delete(from)
    files.set(to, file)
    this.history.rename(projectId, from, to)
    return Promise.resolve(true)
  }

  /** @returns `projectId`'s files, creating the namespace on first write. */
  private filesOf(projectId: string): Map<string, StoredFile> {
    let files = this.projects.get(projectId)
    if (files === undefined) {
      files = new Map<string, StoredFile>()
      this.projects.set(projectId, files)
    }
    return files
  }
}

/** The documents of files in memory, each kept with its file. */
class MemoryDocumentStore implements DocumentStore {
  constructor(private readonly files: MemoryFileStore) {}

  idOf(projectId: string, name: string): Promise<string | undefined> {
    return Promise.resolve(this.files.projects.get(projectId)?.get(name)?.document?.id)
  }

  projectOf(id: string): Promise<string | undefined> {
    return Promise.resolve(this.find(id)?.projectId)
  }

  read(id: string): Promise<StoredDocument | undefined> {
    const found = this.find(id)
    return Promise.resolve(
      found && {
        projectId: found.projectId,
        name: found.name,
        contents: found.file.contents,
        state: found.state,
      },
    )
  }

  create(
    projectId: string,
    name: string,
    id: string,
    state: Uint8Array,
  ): Promise<string | undefined> {
    const file = this.files.projects.get(projectId)?.get(name)
    if (file !== undefined) file.document ??= { id, state }
    return this.idOf(projectId, name)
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
    for (const [projectId, files] of this.files.projects) {
      for (const [name, file] of files) {
        if (file.document?.id === id) {
          return { projectId, name, file, state: file.document.state }
        }
      }
    }
    return undefined
  }
}
