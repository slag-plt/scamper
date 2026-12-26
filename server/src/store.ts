import type { FileEntry } from '../../src/fs/fs'
import type { ProjectEntry, Role } from '../../src/fs/projects'
import { Documents } from './documents'
import { MemoryHistoryStore } from './history-store'
import {
  checksum,
  mayReplace,
  previewOf,
  ProjectGone,
  type DocumentStore,
  type FileStore,
  type NewProject,
  type Projects,
  type Refused,
  type StoredDocument,
  type Transfers,
} from './stores'

/**
 * @param isLive whether its files can be edited live
 * @returns the storage of a server that keeps everything in memory
 */
export function memoryStores(isLive = false) {
  const history = new MemoryHistoryStore()
  const files = new MemoryFileStore(history)
  const documentStore = new MemoryDocumentStore(files)
  const projects = new MemoryProjects(files, history)
  const documents = new Documents(
    { projects, files, documents: documentStore, history }, isLive)
  return { projects, files, history, documentStore, documents }
}

interface StoredProject {
  ownerId: string
  name: string
  isScratch: boolean
  createdAt: Date
  /** The ids of those who have put it out of the way. */
  archivedBy: Set<string>
}

class MemoryProjects implements Projects {
  private readonly projects = new Map<string, StoredProject>()

  constructor(
    private readonly files: MemoryFileStore,
    private readonly history: MemoryHistoryStore,
  ) {}

  scratchOf(userId: string): Promise<string> {
    // Tells whose it is, but is not the id of the account.
    const id = `scratch-of-${userId}`
    if (!this.projects.has(id)) this.add({ id, ownerId: userId, name: 'Scratch' }, true)
    return Promise.resolve(id)
  }

  roleOf(userId: string, projectId: string): Promise<Role | undefined> {
    const isOwner = this.projects.get(projectId)?.ownerId === userId
    return Promise.resolve(isOwner ? 'owner' : undefined)
  }

  list(userId: string): Promise<ProjectEntry[]> {
    const entries = [...this.projects]
      .filter(([, { ownerId }]) => ownerId === userId)
      .map(([id, { ownerId, name, isScratch, createdAt, archivedBy }]) => ({
        id,
        name,
        // There are no accounts here, and so no other name.
        owner: ownerId,
        role: 'owner' as const,
        isScratch,
        isArchived: archivedBy.has(userId),
        changedAt: this.changedAt(id, createdAt).toISOString(),
      }))
    return Promise.resolve(entries.sort((a, b) =>
      b.changedAt.localeCompare(a.changedAt) || a.id.localeCompare(b.id)))
  }

  async create(project: NewProject, files?: Transfers): Promise<Refused | undefined> {
    this.add(project, false)
    const refused = files && (await this.addFiles(project.id, files))
    if (refused !== undefined) await this.remove(project.id)
    return refused
  }

  addFiles(to: string, { from, files }: Transfers): Promise<Refused | undefined> {
    const [source, target] = [this.files.filesOf(from), this.files.projects.get(to)]
    if (target === undefined) return Promise.reject(new ProjectGone())
    const added = new Map<string, StoredFile>()
    for (const { name, as, isMoved } of files) {
      const file = source.get(name)
      if (file === undefined) return Promise.resolve({ missing: name })
      const hasHistory = (id: string, of: string) =>
        this.history.projects.get(id)?.has(of) ?? false
      const isTaken =
        target.has(as) || added.has(as) ||
        (isMoved && hasHistory(from, name) && hasHistory(to, as))
      if (isTaken) return Promise.resolve({ taken: as })
      added.set(as, isMoved ? file : { contents: file.contents, updatedAt: new Date() })
    }
    for (const [name, file] of added) target.set(name, file)
    for (const { name, as, isMoved } of files) {
      if (!isMoved) continue
      source.delete(name)
      this.history.move(from, name, to, as)
    }
    return Promise.resolve(undefined)
  }

  rename(projectId: string, name: string): Promise<boolean> {
    return this.change(projectId, (project) => { project.name = name })
  }

  setArchived(userId: string, projectId: string, isArchived: boolean): Promise<boolean> {
    return this.change(projectId, ({ archivedBy }) => {
      if (isArchived) archivedBy.add(userId)
      else archivedBy.delete(userId)
    })
  }

  remove(projectId: string): Promise<boolean> {
    return this.change(projectId, () => {
      this.projects.delete(projectId)
      this.files.projects.delete(projectId)
      this.history.projects.delete(projectId)
    })
  }

  private add({ id, ownerId, name }: NewProject, isScratch: boolean): void {
    this.projects.set(id, {
      ownerId, name, isScratch, createdAt: new Date(), archivedBy: new Set(),
    })
    this.files.projects.set(id, new Map())
    this.history.projects.set(id, new Map())
  }

  /** @returns when a file of a project was last saved, or it was made if that is later */
  private changedAt(id: string, createdAt: Date): Date {
    const times = [...this.files.filesOf(id).values()].map(({ updatedAt }) => updatedAt)
    return new Date(Math.max(createdAt.getTime(), ...times.map((time) => time.getTime())))
  }

  /** @returns whether there was a project to change, which a Scratch one is not */
  private change(id: string, action: (project: StoredProject) => void): Promise<boolean> {
    const project = this.projects.get(id)
    const isThere = project !== undefined && !project.isScratch
    if (isThere) action(project)
    return Promise.resolve(isThere)
  }
}

interface StoredFile {
  contents: Uint8Array
  updatedAt: Date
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
  /** By project, and then by name. A project has an entry for as long as it is there. */
  readonly projects = new Map<string, Map<string, StoredFile>>()

  constructor(private readonly history: MemoryHistoryStore) {}

  list(projectId: string): Promise<FileEntry[]> {
    const entries = [...this.filesOf(projectId).entries()].map(([name, { contents }]) => ({
      name,
      preview: previewOf(name, contents),
      isDirectory: false,
    }))

    return Promise.resolve(entries.sort((a, b) => a.name.localeCompare(b.name)))
  }

  read(projectId: string, name: string): Promise<Uint8Array | undefined> {
    return Promise.resolve(this.filesOf(projectId).get(name)?.contents)
  }

  exists(projectId: string, name: string): Promise<boolean> {
    return Promise.resolve(this.filesOf(projectId).has(name))
  }

  write(
    projectId: string,
    name: string,
    bytes: Uint8Array,
    expected?: string,
  ): Promise<boolean> {
    const files = this.projects.get(projectId)
    if (files === undefined) return Promise.reject(new ProjectGone())
    const file = files.get(name)
    if (expected !== undefined && !mayReplace(file?.contents, expected)) {
      return Promise.resolve(false)
    }
    files.set(name, { ...file, contents: bytes, updatedAt: new Date() })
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

  /** @returns `projectId`'s files, by name, which are none if it is gone */
  filesOf(projectId: string): Map<string, StoredFile> {
    return this.projects.get(projectId) ?? new Map<string, StoredFile>()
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
    file.updatedAt = new Date()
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
