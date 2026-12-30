import { setTimeout as sleep } from 'node:timers/promises'

/** How much of its time the server works for one person at most, once they have had more. */
const SHARE = 0.1

/** How much it does for them before that, such as to open a few large files at once. */
const AT_ONCE_MS = 2000

/** How often to see whether it works for someone again. */
export const LOOK_MS = 50

/**
 * Keeps count of how long the server works for each person, so that nobody keeps it from all
 * the others (#982). Everything is done by one thread, one thing after the other.
 */
export class FairShare {
  /** When what each person has had, by their id, would be over at their share. */
  private readonly paidAt = new Map<string, number>()

  /** Notes that the server has worked for someone, or less than was noted if `ms` is below 0. */
  spend(userId: string, ms: number): void {
    const from = Math.max(performance.now(), this.paidAt.get(userId) ?? 0)
    this.paidAt.set(userId, from + ms / SHARE)
  }

  /** @returns after how many milliseconds the server works for someone again, 0 for now */
  waitFor(userId: string): number {
    const ahead = (this.paidAt.get(userId) ?? 0) - performance.now()
    return Math.max(0, ahead - AT_ONCE_MS / SHARE)
  }

  /** Waits until the server works for someone, and notes at once what it is about to do. */
  async take(userId: string, ms: number): Promise<void> {
    while (this.waitFor(userId) > 0) await sleep(LOOK_MS, undefined, { ref: false })
    this.spend(userId, ms)
  }
}
