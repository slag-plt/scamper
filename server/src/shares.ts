// Whom projects are shared with (#903). Every change of that is made here, so that nobody
// keeps a file open that they may not.

import { randomBytes } from 'node:crypto'

import type { Access, JoinedProject, Sharing } from '../../src/fs/projects'
import type { Documents } from './documents'
import type { LabStore, Projects, SharingStore } from './stores'

export class Shares {
  constructor(
    private readonly store: SharingStore,
    private readonly projects: Pick<Projects, 'roleOf'>,
    private readonly labs: Pick<LabStore, 'startedBeside'>,
    private readonly documents: Pick<Documents, 'accessChanged' | 'removeUntouched'>,
  ) {}

  // ---------- for a project's owner ----------

  sharingOf(projectId: string): Promise<Sharing> {
    return this.store.sharingOf(projectId)
  }

  /**
   * Makes a link to a project, unless there is one.
   * @returns false for a Scratch project, which stays private
   */
  addLink(projectId: string, access: Access): Promise<boolean> {
    return this.store.addLink(projectId, access, newSecret())
  }

  /** Ends a link. Those who have followed it keep the project. */
  removeLink(projectId: string, access: Access): Promise<void> {
    return this.store.removeLink(projectId, access)
  }

  /**
   * Takes a project from the member `userId`, or from all of them. That ends its links as
   * well: whoever has followed one could do so again.
   */
  remove(projectId: string, userId?: string): Promise<void> {
    return this.change(projectId, userId, this.store.remove(projectId, userId))
  }

  // ---------- for those it is shared with ----------

  /** @returns the project that the link `token` leads `userId` to, if any */
  async follow(userId: string, token: string): Promise<JoinedProject | undefined> {
    const id = await this.store.linked(token)
    if (id === undefined) return undefined

    const before = await this.projects.roleOf(userId, id)
    await this.change(id, userId, this.store.join(userId, token))
    const role = await this.projects.roleOf(userId, id)
    // The link can have ended meanwhile.
    if (role === undefined) return undefined
    const isPartnerNow = role === 'edit' && before !== 'edit'
    return { id, ...(isPartnerNow ? await this.settleOwn(userId, id) : {}) }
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
      if (isRemoved) return { replaced: own.name }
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
  leave(userId: string, projectId: string): Promise<boolean> {
    return this.change(projectId, userId, this.store.leave(userId, projectId))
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
