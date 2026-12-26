import type { Instructor, LabEntry } from '../../src/fs/labs'
import type { ProjectLab } from '../../src/fs/projects'
import type { MemoryProjects } from './store'
import type { LabStore, LinkedLab, NewLab } from './stores'

export interface StoredLab extends Omit<NewLab, 'token'> {
  token: string | null
  createdAt: number
  /** The ids of the instructors that its owner added. */
  staff: Set<string>
}

/**
 * Labs in memory. There are no accounts here, so an id is also the name of whoever has it,
 * and their address.
 */
export class MemoryLabStore implements LabStore {
  /** The ids of those who may run labs. */
  readonly instructors: Set<string>

  private readonly labs: Map<string, StoredLab>

  constructor(
    private readonly projects: MemoryProjects,
    instructors: Iterable<string>,
  ) {
    this.instructors = new Set(instructors)
    this.labs = projects.labs
  }

  isInstructor(userId: string): Promise<boolean> {
    return Promise.resolve(this.instructors.has(userId))
  }

  list(userId: string): Promise<LabEntry[]> {
    return Promise.resolve(
      [...this.labs.values()]
        .filter((lab) => this.runs(userId, lab))
        .sort((a, b) => b.createdAt - a.createdAt || a.id.localeCompare(b.id))
        .map((lab) => this.entryOf(lab, userId)))
  }

  find(userId: string, id: string): Promise<LabEntry | undefined> {
    const lab = this.labs.get(id)
    return Promise.resolve(
      lab !== undefined && this.runs(userId, lab) ? this.entryOf(lab, userId) : undefined)
  }

  create(lab: NewLab): Promise<boolean> {
    const isGood = this.instructors.has(lab.ownerId) && this.canStartFrom(lab, lab.starterId)
    if (isGood) this.labs.set(lab.id, { ...lab, createdAt: Date.now(), staff: new Set() })
    return Promise.resolve(isGood)
  }

  rename(id: string, name: string): Promise<void> {
    return this.change(id, (lab) => { lab.name = name })
  }

  async setStarter(id: string, starterId: string | null): Promise<boolean> {
    const lab = this.labs.get(id)
    if (lab === undefined || !this.canStartFrom(lab, starterId)) return false
    await this.change(id, () => { lab.starterId = starterId })
    return true
  }

  setLink(id: string, token: string | null): Promise<void> {
    return this.change(id, (lab) => { lab.token = token })
  }

  remove(id: string): Promise<void> {
    this.labs.delete(id)
    for (const [, project] of this.projects.inLab(id)) project.labId = undefined
    return Promise.resolve()
  }

  staffOf(id: string): Promise<Instructor[]> {
    const staff = this.labs.get(id)?.staff ?? []
    return Promise.resolve([...staff].map((userId) => ({ id: userId, name: userId })))
  }

  addStaff(id: string, email: string): Promise<boolean> {
    const lab = this.labs.get(id)
    const isGood = lab !== undefined && this.instructors.has(email) && email !== lab.ownerId
    if (isGood) lab.staff.add(email)
    return Promise.resolve(isGood)
  }

  removeStaff(id: string, userId: string): Promise<void> {
    return this.change(id, (lab) => { lab.staff.delete(userId) })
  }

  // ---------- for students ----------

  linked(userId: string, token: string): Promise<LinkedLab | undefined> {
    const lab = [...this.labs.values()].find((each) => each.token === token)
    if (lab === undefined) return Promise.resolve(undefined)

    const { id, name, starterId } = lab
    const projects = this.projects.inLab(id)
      .map(([projectId, { name, ownerId, members }]) => ({
        entry: { id: projectId, name },
        isStarted: ownerId === userId,
        isJoined: members.get(userId) === 'edit',
      }))
    return Promise.resolve({
      id,
      starterId,
      invitation: {
        name,
        instructors: this.instructorsOf(lab),
        started: projects.find(({ isStarted }) => isStarted)?.entry,
        // The one made last, since nothing here says when they joined.
        joined: projects.findLast(({ isJoined }) => isJoined)?.entry,
      },
    })
  }

  labsOf(projects: string[]): Promise<Map<string, ProjectLab>> {
    const found = new Map<string, ProjectLab>()
    for (const id of projects) {
      const lab = this.labs.get(this.projects.projects.get(id)?.labId ?? '')
      if (lab === undefined) continue
      const { name, token } = lab
      found.set(id, { name, instructors: this.instructorsOf(lab), hasLink: token !== null })
    }
    return Promise.resolve(found)
  }

  takeOut(projectId: string): Promise<boolean> {
    const project = this.projects.projects.get(projectId)
    const lab = this.labs.get(project?.labId ?? '')
    if (project !== undefined && lab?.token === null) project.labId = undefined
    return Promise.resolve(project?.labId === undefined)
  }

  private instructorsOf({ ownerId, staff }: StoredLab): string[] {
    return [ownerId, ...staff].filter((userId) => this.instructors.has(userId))
  }

  private runs(userId: string, { ownerId, staff }: StoredLab): boolean {
    return this.instructors.has(userId) && (ownerId === userId || staff.has(userId))
  }

  private canStartFrom({ ownerId }: { ownerId: string }, starterId: string | null): boolean {
    if (starterId === null) return true
    const project = this.projects.projects.get(starterId)
    return project?.ownerId === ownerId && !project.isScratch
  }

  private entryOf({ id, name, ownerId, starterId, token }: StoredLab, userId: string): LabEntry {
    return {
      id,
      name,
      owner: ownerId,
      isOwner: ownerId === userId,
      starter: starterId === null ? null : this.starterOf(starterId),
      link: token,
      groups: this.projects.inLab(id).length,
      editedAt: null,
    }
  }

  private starterOf(id: string): LabEntry['starter'] {
    const project = this.projects.projects.get(id)
    return project === undefined ? 'gone' : { id, name: project.name }
  }

  private change(id: string, action: (lab: StoredLab) => void): Promise<void> {
    const lab = this.labs.get(id)
    if (lab !== undefined) action(lab)
    return Promise.resolve()
  }
}
