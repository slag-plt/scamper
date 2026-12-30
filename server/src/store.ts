import { randomUUID } from 'node:crypto'

import type {
  AccountDetail,
  AccountEntry,
  Deletion,
  LogEntry,
  LogPart,
  LogPerson,
  LogQuery,
  Person,
} from '../../src/fs/admin'
import type { FileEntry } from '../../src/fs/fs'
import type { Access, ProjectEntry, Role, Sharing } from '../../src/fs/projects'
import { AccountProjects } from './account-projects'
import { AccountProblem, generatePassword, goodName, problemsWith, tidied } from './accounts'
import { Documents } from './documents'
import { NAMES_PEOPLE, PART_LENGTH, partOf, type Log, type LoggedEvent } from './event-log'
import { MemoryHistoryStore } from './history-store'
import { MemoryLabStore, type StoredLab } from './lab-store'
import { Labs } from './labs'
import { countedBytes, type Usage } from './limits'
import { MemoryNotices } from './notices'
import { Shares } from './shares'
import {
  checksum,
  mayReplace,
  previewOf,
  ProjectGone,
  type Accounts,
  type Census,
  type DocumentStore,
  type FileStore,
  type LinkedProject,
  type NewProject,
  type Owned,
  type Projects,
  type Refused,
  type SharingStore,
  type StoredDocument,
  type Transfers,
  type Unshared,
} from './stores'

/**
 * @param staff the ids of those who may run labs, and administer the server
 * @returns the storage of a server that keeps everything in memory
 */
export function memoryStores(staff: string[] = []) {
  const history = new MemoryHistoryStore()
  const files = new MemoryFileStore(history)
  const documentStore = new MemoryDocumentStore(files)
  const projects = new MemoryProjects(files, history, new Set(staff))
  const people = new Map<string, MemoryAccount>()
  const log = new MemoryLog(people)
  const accounts = new MemoryAccounts(people, projects, files, history, log, staff)
  const labStore = new MemoryLabStore(projects, files)
  const documents = new Documents(
    { projects, files, documents: documentStore, history, labs: labStore })
  const sharingStore = new MemorySharingStore(projects)
  const shares = new Shares(sharingStore, projects, labStore, documents, log)
  const labs = new Labs(labStore, projects, files, documents, log)
  const accountProjects = new AccountProjects({ projects, shares, labs, files, documents, log })
  const census = (): Promise<Census> => {
    const histories = [...history.projects.values()].flatMap((project) => [...project.values()])
    return Promise.resolve({
      accounts: accounts.accounts.size,
      files: [...files.projects.values()].reduce((sum, { size }) => sum + size, 0),
      versions: histories.reduce((sum, { snapshots }) => sum + snapshots.length, 0),
      database: null,
    })
  }
  return {
    accounts, accountProjects, projects, sharingStore, shares, labStore, labs, files, history,
    documentStore, documents, log, census, notices: new MemoryNotices(),
  }
}

interface StoredEvent extends LoggedEvent {
  id: number
  at: string
  isByScript: boolean
}

/** The log of a server that has just started, which forgets nothing until it ends. */
export class MemoryLog implements Log {
  readonly events: StoredEvent[] = []

  /** @param people the accounts there are, by their ids */
  constructor(private readonly people: ReadonlyMap<string, MemoryAccount>) {}

  note(event: LoggedEvent): Promise<void> {
    this.events.push({
      ...event,
      id: this.events.length + 1,
      at: new Date().toISOString(),
      isByScript: event.actorId === undefined,
    })
    return Promise.resolve()
  }

  list({ kinds, person, since, before }: LogQuery): Promise<LogPart> {
    const found = this.events.toReversed().filter(({ id, at, kind, actorId, subjectId }) =>
      (kinds?.includes(kind) ?? true) &&
      (person === undefined || actorId === person || subjectId === person) &&
      (since === undefined || at >= since) &&
      (before === undefined || id < before.id))
    return Promise.resolve(partOf(found.slice(0, PART_LENGTH + 1).map((event): LogEntry => ({
      id: event.id,
      at: event.at,
      kind: event.kind,
      actor: event.isByScript ? 'script' : this.personWith(event.actorId),
      subject: this.personWith(event.subjectId),
      name: event.name ?? null,
      detail: event.detail ?? null,
    }))))
  }

  /** Says from now on of nothing that it was that person. */
  forget(userId: string): void {
    for (const event of this.events) {
      if (event.subjectId === userId && NAMES_PEOPLE.includes(event.kind)) {
        event.name = undefined
        event.detail = undefined
      }
      if (event.actorId === userId) event.actorId = undefined
      if (event.subjectId === userId) event.subjectId = undefined
    }
  }

  private personWith(id: string | null | undefined): LogPerson | null {
    const account = this.people.get(id ?? '')
    return id == null || account === undefined
      ? null
      : { id, name: account.name, email: account.email }
  }
}

interface StoredProject {
  ownerId: string
  name: string
  isScratch: boolean
  /** With the files that it was made with, which are no newer than it. */
  createdAt: Date
  /** The ids of those who have put it out of the way. */
  archivedBy: Set<string>
  /** The token of each link. */
  links: Map<Access, string>
  /** What each member may do, by their ids. */
  members: Map<string, Access>
  /** The id of the lab that its owner started it from. */
  labId?: string
  /** The last edit by one of its students since then. */
  edited?: { at: Date; file?: StoredFile; place: string | null }
}

export class MemoryProjects implements Projects {
  readonly projects = new Map<string, StoredProject>()
  /** All labs, which are `MemoryLabStore`'s to change. */
  readonly labs = new Map<string, StoredLab>()

  /** @param instructors the ids of those who may run labs */
  constructor(
    private readonly files: MemoryFileStore,
    private readonly history: MemoryHistoryStore,
    readonly instructors: Set<string>,
  ) {}

  scratchOf(userId: string): Promise<string> {
    // Tells whose it is, but is not the id of the account.
    const id = `scratch-of-${userId}`
    if (!this.projects.has(id)) this.add({ id, ownerId: userId, name: 'Scratch' }, true)
    return Promise.resolve(id)
  }

  roleOf(userId: string, projectId: string): Promise<Role | undefined> {
    const project = this.projects.get(projectId)
    if (project === undefined) return Promise.resolve(undefined)
    const access = project.members.get(userId)
    const lab = this.labs.get(project.labId ?? '')
    if (project.ownerId === userId) return Promise.resolve('owner')
    if (access === 'edit') return Promise.resolve('edit')
    return Promise.resolve(
      lab !== undefined && this.runsLab(userId, lab) ? 'instructor' : access)
  }

  /** @returns whether someone runs a lab, by the rule of `RUNS_LAB` in mariadb-labs.ts */
  runsLab(userId: string, { ownerId, staff }: StoredLab): boolean {
    return this.instructors.has(userId) && (ownerId === userId || staff.has(userId))
  }

  async list(userId: string): Promise<ProjectEntry[]> {
    const listed = [...this.projects.keys()].filter((id) => this.isListed(userId, id))
    const entries = await Promise.all(listed.map((id) => this.find(userId, id)))
    return entries.filter((entry) => entry !== undefined).sort((a, b) =>
      b.changedAt.localeCompare(a.changedAt) || a.id.localeCompare(b.id))
  }

  async find(userId: string, projectId: string): Promise<ProjectEntry | undefined> {
    const project = this.projects.get(projectId)
    const role = await this.roleOf(userId, projectId)
    if (project === undefined || role === undefined) return undefined
    const { ownerId, name, isScratch, createdAt, archivedBy, members } = project
    return {
      id: projectId,
      name,
      // There are no accounts here, and so no other name.
      owner: ownerId,
      role,
      others: [ownerId, ...members.keys()].filter((other) => other !== userId),
      isScratch,
      isArchived: archivedBy.has(userId),
      changedAt: this.changedAt(projectId, createdAt).toISOString(),
    }
  }

  infoOf(projectId: string): Promise<Owned | undefined> {
    const project = this.projects.get(projectId)
    return Promise.resolve(project && { ownerId: project.ownerId, name: project.name })
  }

  usageOf(ownerId: string): Promise<Usage> {
    const own = [...this.projects].filter(([, project]) => project.ownerId === ownerId)
    const sizes = own.flatMap(([id]) => [
      ...[...this.files.filesOf(id).values()].flatMap(({ contents, document }) =>
        [contents.length, ...(document === undefined ? [] : [document.state.length])]),
      ...this.history.sizesIn(id),
    ])
    return Promise.resolve({ projects: own.length, bytes: countedBytes(sizes) })
  }

  private isListed(userId: string, projectId: string): boolean {
    const project = this.projects.get(projectId)
    return project?.ownerId === userId || (project?.members.has(userId) ?? false)
  }

  async create(project: NewProject, files?: Transfers): Promise<Refused | undefined> {
    const { ownerId, labId } = project
    if (labId !== undefined) {
      if (!this.labs.has(labId)) throw new Error('The lab is gone')
      const isStarted = this.inLab(labId).some(([, other]) => other.ownerId === ownerId)
      if (isStarted) throw new Error('They have started that lab before')
    }
    const made = this.add(project, false)
    const refused = files && (await this.addFiles(project.id, files))
    made.createdAt = new Date()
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
    if (!this.isListed(userId, projectId)) return Promise.resolve(false)
    return this.change(projectId, ({ archivedBy }) => {
      if (isArchived) archivedBy.add(userId)
      else archivedBy.delete(userId)
    })
  }

  remove(projectId: string): Promise<boolean> {
    if (this.projects.get(projectId)?.members.size !== 0) return Promise.resolve(false)
    return this.change(projectId, () => {
      this.projects.delete(projectId)
      this.files.projects.delete(projectId)
      this.history.projects.delete(projectId)
    })
  }

  /** @returns the projects that were started from a lab, with their ids */
  inLab(labId: string): [string, StoredProject][] {
    return [...this.projects].filter(([, project]) => project.labId === labId)
  }

  private add({ id, ownerId, name, labId }: NewProject, isScratch: boolean): StoredProject {
    const project: StoredProject = {
      ownerId, name, isScratch, labId, createdAt: new Date(),
      archivedBy: new Set(), links: new Map(), members: new Map(),
    }
    this.projects.set(id, project)
    this.files.projects.set(id, new Map())
    this.history.projects.set(id, new Map())
    return project
  }

  /** @returns when a file of a project was last saved, or it was made if that is later */
  changedAt(id: string, createdAt: Date): Date {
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

/** What nothing else here says of an account. */
type MemoryAccount =
  Pick<AccountEntry, 'name' | 'email' | 'createdAt' | 'activeAt' | 'isUnused'>

/** Accounts in memory: only those that are put here, since there is no sign-in. */
export class MemoryAccounts implements Accounts {
  readonly administrators: Set<string>
  /** Those that were made or changed here, by the ids of the accounts. */
  readonly passwords = new Map<string, string>()

  /**
   * @param accounts by their ids
   * @param staff the ids of the accounts to begin with, which administer the server
   */
  constructor(
    readonly accounts: Map<string, MemoryAccount>,
    private readonly projects: MemoryProjects,
    private readonly files: MemoryFileStore,
    private readonly history: MemoryHistoryStore,
    private readonly log: MemoryLog,
    staff: string[],
  ) {
    this.administrators = new Set(staff)
    for (const id of staff) this.add(id)
  }

  /** Makes an account. Its id is also its name and address, unless `account` has others. */
  add(id: string, account: Partial<MemoryAccount> = {}): void {
    this.accounts.set(id, {
      name: id, email: id, createdAt: new Date().toISOString(), activeAt: null, isUnused: false,
      ...account,
    })
  }

  isAdministrator(userId: string): Promise<boolean> {
    return Promise.resolve(this.administrators.has(userId))
  }

  hasPassword(id: string, password: string): Promise<boolean> {
    return Promise.resolve(this.passwords.get(id) === password)
  }

  list(): Promise<AccountEntry[]> {
    return Promise.resolve([...this.accounts].map(([id, account]) => ({
      id,
      ...account,
      isInstructor: this.projects.instructors.has(id),
      isAdministrator: this.administrators.has(id),
      files: this.filesIn(this.ownedBy([id])).length,
    })))
  }

  idOf(id: string): Promise<string | undefined> {
    return Promise.resolve(this.accounts.has(id) ? id : undefined)
  }

  async describe(id: string): Promise<AccountDetail | undefined> {
    const entry = (await this.list()).find((each) => each.id === id)
    if (entry === undefined) return undefined
    const own = this.ownedBy([id])
    const histories = own.flatMap(([projectId]) =>
      [...(this.history.projects.get(projectId)?.values() ?? [])])
    return {
      ...entry,
      updatedAt: entry.createdAt,
      sessions: 0,
      projects: own.length,
      size: this.filesIn(own).reduce((sum, { contents }) => sum + contents.length, 0),
      histories: histories.length,
      snapshots: histories.reduce((sum, { snapshots }) => sum + snapshots.length, 0),
    }
  }

  problemsWith(people: Person[]): Promise<(string | null)[]> {
    return Promise.resolve(problemsWith(people, this.addresses()))
  }

  // Which waits for nothing in between, or two could make the same account.
  async create(newOne: Person, by: string | undefined): Promise<string> {
    const person = tidied(newOne)
    this.refuse(person, [...this.accounts])
    // Someone who has another address by now can have had this one before.
    const id = this.accounts.has(person.email) ? randomUUID() : person.email
    this.add(id, { ...person, isUnused: true })
    const password = this.setPassword(id)
    await this.log.note({ kind: 'account-made', actorId: by, subjectId: id })
    return password
  }

  async rename(id: string, name: string, by: string | undefined): Promise<void> {
    const account = this.accounts.get(id)
    const [before, now] = [account?.name, goodName(name)]
    if (account === undefined || now === before) return
    account.name = now
    await this.log.note(
      { kind: 'account-renamed', actorId: by, subjectId: id, name: now, detail: before })
  }

  async changeAddress(
    id: string,
    newOne: string,
    by: string | undefined,
  ): Promise<{ email: string; before: string }> {
    const account = this.accounts.get(id)
    if (account === undefined) throw new Error('There is no such account')
    const before = account.email
    const person = tidied({ name: account.name, email: newOne })
    this.refuse(person, [...this.accounts].filter(([other]) => other !== id))
    const { email } = person
    account.email = email
    if (email !== before) {
      await this.log.note({ kind: 'changed-address', actorId: by, subjectId: id, detail: before })
    }
    return { email, before }
  }

  async resetPassword(id: string, by: string | undefined): Promise<string> {
    const password = this.setPassword(id)
    await this.log.note({ kind: 'password-reset', actorId: by, subjectId: id })
    return password
  }

  private setPassword(id: string): string {
    const password = generatePassword()
    this.passwords.set(id, password)
    return password
  }

  async setInstructor(id: string, isOne: boolean, by: string | undefined): Promise<void> {
    const { instructors } = this.projects
    if (instructors.has(id) === isOne) return
    if (isOne) instructors.add(id)
    else instructors.delete(id)
    await this.log.note(
      { kind: isOne ? 'instructor-made' : 'instructor-ended', actorId: by, subjectId: id })
  }

  signOut(id: string, by: string | undefined): Promise<void> {
    return this.log.note({ kind: 'signed-out', actorId: by, subjectId: id })
  }

  deletionOf(ids: string[]): Promise<Deletion> {
    const own = this.ownedBy(ids).map((each) => ({ each, heir: heirOf(each[1], ids) }))
    const going = own.filter(({ heir }) => heir === undefined).map(({ each }) => each)
    return Promise.resolve({
      projects: going.length,
      files: this.filesIn(going).length,
      labs: this.labsOf(ids).length,
      labStaff: [...this.accounts]
        .filter(([id]) => !ids.includes(id) &&
          this.labsOf(ids).some((lab) => this.projects.runsLab(id, lab)))
        .map(([, { name }]) => name).sort(),
      staying: own.flatMap(({ each: [, { name }], heir }) => heir === undefined
        ? []
        : [{ name, heir: this.accounts.get(heir)?.name ?? heir }]),
    })
  }

  async remove(id: string, by: string | undefined): Promise<void> {
    const account = this.accounts.get(id)
    if (account === undefined) return
    const events: LoggedEvent[] =
      this.labsOf([id]).map(({ name }) => ({ kind: 'lab-deleted', name }))
    for (const [projectId, project] of this.ownedBy([id])) {
      const heir = heirOf(project, [])
      const { name, links, members, labId } = project
      if (links.size > 0 || members.size > 0 || labId !== undefined) {
        events.push(heir === undefined
          ? { kind: 'project-deleted', name }
          : { kind: 'project-passed-on', subjectId: heir, name })
      }
      if (heir === undefined) {
        this.projects.projects.delete(projectId)
        this.files.projects.delete(projectId)
        this.history.projects.delete(projectId)
      } else {
        project.ownerId = heir
        project.members.delete(heir)
      }
    }
    for (const { members } of this.projects.projects.values()) members.delete(id)
    for (const lab of this.labsOf([id])) this.projects.labs.delete(lab.id)
    this.accounts.delete(id)
    this.log.forget(id)
    for (const event of events) await this.log.note({ ...event, actorId: by })
    await this.log.note({ kind: 'account-deleted', actorId: by, name: account.email })
  }

  /** @throws AccountProblem if `person` can have no account beside `others` */
  private refuse(person: Person, others: [string, MemoryAccount][]): void {
    const [problem] = problemsWith([person], others.map(([, { email }]) => email))
    const [existingId] = others.find(([, { email }]) => email === person.email) ?? []
    if (problem !== null) throw new AccountProblem(problem, existingId)
  }

  private addresses(): string[] {
    return [...this.accounts.values()].map(({ email }) => email)
  }

  /** @returns the projects of these accounts, with their ids */
  private ownedBy(ids: string[]): [string, StoredProject][] {
    return [...this.projects.projects].filter(([, { ownerId }]) => ids.includes(ownerId))
  }

  private filesIn(projects: [string, StoredProject][]): StoredFile[] {
    return projects.flatMap(([id]) => [...this.files.filesOf(id).values()])
  }

  private labsOf(ids: string[]): StoredLab[] {
    return [...this.projects.labs.values()].filter(({ ownerId }) => ids.includes(ownerId))
  }
}

/** @returns whose a project is without its owner and `others`, if anyone else may edit it */
function heirOf({ members }: StoredProject, others: string[]): string | undefined {
  return [...members].find(([id, access]) => access === 'edit' && !others.includes(id))?.[0]
}

class MemorySharingStore implements SharingStore {
  constructor(private readonly projects: MemoryProjects) {}

  sharingOf(projectId: string): Promise<Sharing> {
    const { links, members } = this.get(projectId) ?? { links: [], members: [] }
    return Promise.resolve({
      links: Object.fromEntries(links),
      members: [...members].map(([id, access]) => ({ id, name: id, access })),
    })
  }

  addLink(projectId: string, access: Access, token: string): Promise<string | undefined> {
    const project = this.get(projectId)
    if (project === undefined || project.isScratch) return Promise.resolve(undefined)
    if (!project.links.has(access)) project.links.set(access, token)
    return Promise.resolve(project.links.get(access))
  }

  removeLink(projectId: string, access: Access): Promise<boolean> {
    return Promise.resolve(this.get(projectId)?.links.delete(access) ?? false)
  }

  remove(projectId: string, userId?: string): Promise<Unshared> {
    const project = this.get(projectId)
    if (project === undefined) return Promise.resolve({ links: [], members: [] })
    const links = [...project.links.keys()]
    const members = [...project.members.keys()].filter((id) => id === (userId ?? id))
    project.links.clear()
    for (const id of members) project.members.delete(id)
    return Promise.resolve({ links, members })
  }

  linked(token: string): Promise<LinkedProject | undefined> {
    const link = this.follow(token)
    if (link === undefined) return Promise.resolve(undefined)
    const { id, name, ownerId, access } = link
    return Promise.resolve({ id, name, owner: ownerId, access })
  }

  join(userId: string, token: string): Promise<Access | undefined> {
    const link = this.follow(token)
    link?.archivedBy.delete(userId)
    if (link === undefined || link.ownerId === userId) return Promise.resolve(undefined)
    const before = link.members.get(userId)
    if (before === 'edit' || before === link.access) return Promise.resolve(undefined)
    link.members.set(userId, link.access)
    return Promise.resolve(link.access)
  }

  leave(userId: string, projectId: string): Promise<boolean> {
    return Promise.resolve(this.get(projectId)?.members.delete(userId) ?? false)
  }

  private get(projectId: string): StoredProject | undefined {
    return this.projects.projects.get(projectId)
  }

  /** @returns the project that a link is to, and what it lets one do */
  private follow(token: string) {
    for (const [id, project] of this.projects.projects) {
      for (const [access, each] of project.links) {
        if (each === token) return { ...project, id, access }
      }
    }
    return undefined
  }
}

export interface StoredFile {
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
export class MemoryFileStore implements FileStore {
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

  async names(projectId: string): Promise<string[]> {
    return (await this.list(projectId)).map(({ name }) => name)
  }

  read(projectId: string, name: string): Promise<Uint8Array | undefined> {
    return Promise.resolve(this.filesOf(projectId).get(name)?.contents)
  }

  exists(projectId: string, name: string): Promise<boolean> {
    return Promise.resolve(this.filesOf(projectId).has(name))
  }

  sizeOf(projectId: string, names: string[]): Promise<number> {
    const files = this.filesOf(projectId)
    return Promise.resolve(
      names.reduce((sum, name) => sum + (files.get(name)?.contents.length ?? 0), 0))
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
    const now = { contents: bytes, updatedAt: new Date() }
    // The same one as before, which a lab may know as the last that was edited.
    if (file === undefined) files.set(name, now)
    else Object.assign(file, now)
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
export class MemoryDocumentStore implements DocumentStore {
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
    newId = id,
  ): Promise<boolean> {
    const file = this.find(id)?.file
    if (file === undefined || checksum(file.contents) !== expected) {
      return Promise.resolve(false)
    }
    file.contents = contents
    file.updatedAt = new Date()
    file.document = { id: newId, state }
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
