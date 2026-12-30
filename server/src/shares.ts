// Whom projects are shared with (#903). Every change of that is made here, so that nobody
// keeps a file open that they may not, and that the log has it (#920).

import { randomBytes } from 'node:crypto'

import type { Access, JoinedProject, ProjectInvitation, Sharing } from '../../src/fs/projects'
import type { Documents } from './documents'
import { noteAbout, type Log, type LoggedEvent } from './event-log'
import type { LabStore, Projects, SharingStore } from './stores'

export class Shares {
  constructor(
    private readonly store: SharingStore,
    private readonly projects: Pick<Projects, 'roleOf' | 'infoOf'>,
    private readonly labs: Pick<LabStore, 'isInLab' | 'startedBeside' | 'startingFrom'>,
    private readonly documents:
      Pick<Documents, 'accessChanged' | 'removeProject' | 'removeUntouched'>,
    private readonly log: Pick<Log, 'note'>,
  ) {}

  // ---------- for a project's owner ----------

  sharingOf(projectId: string): Promise<Sharing> {
    return this.store.sharingOf(projectId)
  }

  /**
   * Makes a link to a project, unless there is one.
   * @returns false for a Scratch project, which stays private
   */
  async addLink(projectId: string, access: Access): Promise<boolean> {
    const link = newSecret()
    const existing = await this.store.addLink(projectId, access, link)
    if (existing === link) await this.note(projectId, { kind: 'link-made', detail: access })
    return existing !== undefined
  }

  /** Ends a link. Those who have followed it keep the project. */
  async removeLink(projectId: string, access: Access): Promise<void> {
    if (await this.store.removeLink(projectId, access)) {
      await this.note(projectId, { kind: 'link-ended', detail: access })
    }
  }

  /**
   * Takes a project from the member `userId`, or from all of them. That ends its links as
   * well: whoever has followed one could do so again.
   */
  async remove(projectId: string, userId?: string): Promise<void> {
    const { links, members } =
      await this.change(projectId, userId, this.store.remove(projectId, userId))
    for (const access of links) await this.note(projectId, { kind: 'link-ended', detail: access })
    for (const subjectId of members) await this.note(projectId, { kind: 'member-removed', subjectId })
  }

  /**
   * Deletes a project for good, but not one that others have. The log only has it if they
   * could, by a link or through a lab.
   * @param owner who asks for it
   * @returns whether it did
   */
  async removeProject(projectId: string, owner: string): Promise<boolean> {
    const project = await this.projects.infoOf(projectId)
    const { links } = await this.store.sharingOf(projectId)
    const isShared = Object.keys(links).length > 0 || (await this.labs.isInLab(projectId))
    const labs = await this.labs.startingFrom(projectId)
    if (!(await this.documents.removeProject(projectId, owner))) return false
    if (isShared) await noteAbout(this.log, project, { kind: 'project-deleted' })
    for (const lab of labs) await noteAbout(this.log, lab, { kind: 'lab-starter-removed' })
    return true
  }

  // ---------- for those it is shared with ----------

  /** @returns what the link `token` leads `userId` to, if anything. That changes nothing. */
  async invitation(userId: string, token: string): Promise<ProjectInvitation | undefined> {
    const link = await this.store.linked(token)
    if (link === undefined) return undefined
    const { id, name, owner, access } = link
    // Not by their role, which does not tell whether someone who runs its lab has joined.
    const { members } = await this.store.sharingOf(id)
    const has = members.find((member) => member.id === userId)?.access
    const isOwner = (await this.projects.infoOf(id))?.ownerId === userId
    return { name, owner, access, isTheirs: isOwner || has === 'edit' || has === access }
  }

  /**
   * Makes `userId` a member of the project that the link `token` is to.
   * @returns that project, or undefined if the link leads nowhere
   */
  async follow(userId: string, token: string): Promise<JoinedProject | undefined> {
    const { id } = await this.store.linked(token) ?? {}
    if (id === undefined) return undefined

    const access = await this.change(id, userId, this.store.join(userId, token))
    // The link can have ended meanwhile.
    if ((await this.projects.roleOf(userId, id)) === undefined) return undefined
    if (access === undefined) return { id }
    await this.note(id, { kind: 'joined', detail: access }, userId)
    return { id, ...(access === 'edit' ? await this.settleOwn(userId, id) : {}) }
  }

  /**
   * Deletes what someone has started from a lab before they joined a partner there, unless
   * something has happened in it.
   * @returns what became of it, if there is such a project
   */
  private async settleOwn(
    userId: string,
    joinedId: string,
  ): Promise<Pick<JoinedProject, 'replaced' | 'own'>> {
    try {
      const own = await this.labs.startedBeside(joinedId, userId)
      if (own === undefined) return {}
      const isRemoved = await this.documents.removeUntouched(own.id, userId)
      if (isRemoved) {
        const { name } = own
        await noteAbout(this.log, { ownerId: userId, name }, { kind: 'project-deleted' })
        return { replaced: name }
      }
      // Another tab can have followed the link at the same moment, and it is gone by now.
      const stays = await this.labs.startedBeside(joinedId, userId)
      return stays === undefined ? {} : { own: stays }
    } catch (error) {
      // They have joined all the same, and one project too many does no harm.
      console.error('Could not settle a project of a lab:', error)
      return {}
    }
  }

  /** Gives up a project. @returns false if `userId` was no member of it */
  async leave(userId: string, projectId: string): Promise<boolean> {
    const hasLeft = await this.change(projectId, userId, this.store.leave(userId, projectId))
    if (hasLeft) await this.note(projectId, { kind: 'left' }, userId)
    return hasLeft
  }

  /** As `noteAbout`, for a project that is still there. */
  private async note(projectId: string, event: Omit<LoggedEvent, 'actorId'>, by?: string) {
    await noteAbout(this.log, await this.projects.infoOf(projectId), event, by)
  }

  /**
   * Waits for a change of who has a project, and has it take effect on open pages.
   * @param userId whom it is about, or undefined for everyone
   */
  private async change<T>(
    projectId: string,
    userId: string | undefined,
    making: Promise<T>,
  ): Promise<T> {
    try {
      return await making
    } finally {
      // Also if it failed: it is made all the same if only the answer was lost.
      await this.documents.accessChanged(projectId, userId)
    }
  }
}

/** @returns the secret part of a link. Too long to guess, since it is all that it takes. */
export function newSecret(): string {
  return randomBytes(16).toString('base64url')
}
