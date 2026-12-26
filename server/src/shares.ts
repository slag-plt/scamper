// Whom projects are shared with (#903). Every change of that is made here, so that nobody
// keeps a file open that they may not.

import { randomBytes } from 'node:crypto'

import type { Access, Sharing } from '../../src/fs/projects'
import type { Documents } from './documents'
import type { Projects, SharingStore } from './stores'

export class Shares {
  constructor(
    private readonly store: SharingStore,
    private readonly projects: Pick<Projects, 'roleOf'>,
    private readonly documents: Pick<Documents, 'accessChanged'>,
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

  /** @returns the id of the project that the link `token` leads `userId` to, if any */
  async follow(userId: string, token: string): Promise<string | undefined> {
    const projectId = await this.store.linked(token)
    if (projectId === undefined) return undefined

    await this.change(projectId, userId, this.store.join(userId, token))
    // The link can have ended meanwhile.
    return (await this.projects.roleOf(userId, projectId)) && projectId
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
