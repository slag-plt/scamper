import type { Group, Instructor, LabEntry } from '../../src/fs/labs'
import type { ProjectLab } from '../../src/fs/projects'
import type { MemoryFileStore, MemoryProjects } from './store'
import type {
  LabStore,
  LinkedLab,
  NewLab,
  Owned,
  ProjectEdit,
  StartedProject,
} from './stores'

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
  private readonly labs: Map<string, StoredLab>
  private readonly instructors: Set<string>

  constructor(
    private readonly projects: MemoryProjects,
    private readonly files: MemoryFileStore,
  ) {
    this.labs = projects.labs
    this.instructors = projects.instructors
  }

  isInstructor(userId: string): Promise<boolean> {
    return Promise.resolve(this.instructors.has(userId))
  }

  list(userId: string): Promise<LabEntry[]> {
    return Promise.resolve(
      [...this.labs.values()]
        .filter((lab) => this.projects.runsLab(userId, lab))
        .sort((a, b) => b.createdAt - a.createdAt || a.id.localeCompare(b.id))
        .map((lab) => this.entryOf(lab, userId)))
  }

  find(userId: string, id: string): Promise<LabEntry | undefined> {
    const lab = this.labs.get(id)
    return Promise.resolve(
      lab !== undefined && this.projects.runsLab(userId, lab) ? this.entryOf(lab, userId) : undefined)
  }

  infoOf(id: string): Promise<Owned | undefined> {
    const lab = this.labs.get(id)
    return Promise.resolve(lab && { ownerId: lab.ownerId, name: lab.name })
  }

  create(lab: NewLab): Promise<boolean> {
    const isGood = this.instructors.has(lab.ownerId) && this.canStartFrom(lab, lab.starterId)
    if (isGood) this.labs.set(lab.id, { ...lab, createdAt: Date.now(), staff: new Set() })
    return Promise.resolve(isGood)
  }

  rename(id: string, name: string): Promise<void> {
    return this.change(id, (lab) => { lab.name = name })
  }

  setStarter(id: string, starterId: string | null): Promise<boolean | undefined> {
    const lab = this.labs.get(id)
    if (lab === undefined || !this.canStartFrom(lab, starterId)) return Promise.resolve(undefined)
    const isNew = lab.starterId !== starterId
    lab.starterId = starterId
    return Promise.resolve(isNew)
  }

  startingFrom(projectId: string): Promise<Owned[]> {
    return Promise.resolve([...this.labs.values()].filter(({ starterId }) => starterId === projectId))
  }

  setLink(id: string, token: string | null): Promise<boolean> {
    const lab = this.labs.get(id)
    if (lab === undefined || lab.token === token) return Promise.resolve(false)
    lab.token = token
    return Promise.resolve(true)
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

  removeStaff(id: string, userId: string): Promise<boolean> {
    return Promise.resolve(this.labs.get(id)?.staff.delete(userId) ?? false)
  }

  projectsOf(id: string): Promise<string[]> {
    return Promise.resolve(this.projects.inLab(id).map(([projectId]) => projectId))
  }

  groupsOf(id: string): Promise<Group[]> {
    const groups = this.projects.inLab(id)
      .sort(([a, { ownerId }], [b, other]) =>
        ownerId.localeCompare(other.ownerId) || a.localeCompare(b))
      .map(([projectId, { ownerId, members, createdAt, edited }]) => {
        const file = [...this.files.filesOf(projectId)].find(([, each]) => each === edited?.file)
        const partners = [...members].filter(([, access]) => access === 'edit')
        return {
          id: projectId,
          people: [ownerId, ...partners.map(([userId]) => userId)]
            .map((userId) => ({ id: userId, name: userId, email: userId })),
          startedAt: createdAt.toISOString(),
          editedAt: edited?.at.toISOString() ?? null,
          file: file?.[0] ?? null,
          doc: file?.[1].document?.id ?? null,
          place: (file && edited?.place) ?? null,
        }
      })
    return Promise.resolve(groups)
  }

  isInLab(projectId: string): Promise<boolean> {
    return Promise.resolve(this.projects.projects.get(projectId)?.labId !== undefined)
  }

  mayWatch(userId: string, id: string, projectId: string): Promise<boolean> {
    const lab = this.labs.get(id)
    return Promise.resolve(
      lab !== undefined && this.projects.projects.get(projectId)?.labId === id &&
        this.projects.runsLab(userId, lab))
  }

  noteEdit({ projectId, userId, at, where }: ProjectEdit): Promise<void> {
    const project = this.projects.projects.get(projectId)
    if (project?.labId === undefined) return Promise.resolve()
    const { ownerId, members, edited } = project
    const isStudent = ownerId === userId || members.get(userId) === 'edit'
    if (isStudent && (edited === undefined || edited.at <= at)) {
      const file = where && this.files.filesOf(projectId).get(where.file)
      project.edited = where === undefined
        ? { place: null, ...edited, at }
        : { at, file, place: where.place }
    }
    return Promise.resolve()
  }

  // ---------- for students ----------

  linked(userId: string, token: string): Promise<LinkedLab | undefined> {
    const lab = [...this.labs.values()].find((each) => each.token === token)
    if (lab === undefined) return Promise.resolve(undefined)

    const { id, ownerId, name, starterId } = lab
    const projects = this.projects.inLab(id)
      .map(([projectId, project]) => ({
        entry: { id: projectId, name: project.name },
        isStarted: project.ownerId === userId,
        isJoined: project.members.get(userId) === 'edit',
      }))
    return Promise.resolve({
      id,
      ownerId,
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
      const instructors = this.instructorsOf(lab)
      found.set(id, { id: lab.id, name, instructors, hasLink: token !== null })
    }
    return Promise.resolve(found)
  }

  takeOut(projectId: string): Promise<boolean> {
    const project = this.projects.projects.get(projectId)
    const lab = this.labs.get(project?.labId ?? '')
    if (project !== undefined && lab?.token === null) project.labId = undefined
    return Promise.resolve(project?.labId === undefined)
  }

  startedBeside(projectId: string, userId: string): Promise<StartedProject | undefined> {
    const labId = this.projects.projects.get(projectId)?.labId
    const own = labId === undefined ? undefined : this.projects.inLab(labId)
      .find(([, { ownerId }]) => ownerId === userId)
    return Promise.resolve(own && { id: own[0], name: own[1].name })
  }

  removeUntouched(projectId: string, userId: string): Promise<boolean> {
    const project = this.projects.projects.get(projectId)
    if (project === undefined) return Promise.resolve(false)
    const { ownerId, labId, edited, createdAt } = project
    const isUntouched = labId !== undefined && edited === undefined &&
      this.projects.changedAt(projectId, createdAt) <= createdAt &&
      [...this.labs.values()].every(({ starterId }) => starterId !== projectId)
    // Which leaves one that somebody else has.
    return ownerId === userId && isUntouched
      ? this.projects.remove(projectId)
      : Promise.resolve(false)
  }

  private instructorsOf({ ownerId, staff }: StoredLab): string[] {
    return [ownerId, ...staff].filter((userId) => this.instructors.has(userId))
  }

  private canStartFrom({ ownerId }: { ownerId: string }, starterId: string | null): boolean {
    if (starterId === null) return true
    const project = this.projects.projects.get(starterId)
    return project?.ownerId === ownerId && !project.isScratch
  }

  private entryOf({ id, name, ownerId, starterId, token }: StoredLab, userId: string): LabEntry {
    const projects = this.projects.inLab(id)
    const edits = projects.flatMap(([, { edited }]) => edited?.at.toISOString() ?? [])
    return {
      id,
      name,
      owner: ownerId,
      isOwner: ownerId === userId,
      starter: starterId === null ? null : this.starterOf(starterId),
      link: token,
      groups: projects.length,
      editedAt: edits.sort().at(-1) ?? null,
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
