// Slows down whoever guesses a password (#990). It is always at most a minute until the next
// try. But that is for whoever is first, so someone who guesses all the time from the same
// address as the owner of an account can keep them out as long.

import { AccountProblem } from './accounts'

/** How many wrong passwords in a row it takes until someone has to wait. */
const FREE_TRIES = 10

/** How long the first wait is, which doubles with each further try, and the longest. */
const FIRST_WAIT_MS = 1000
const MAX_WAIT_MS = 60_000

/** After how long without a try all are forgotten. No more can be made that way than one by one. */
const FORGET_AFTER_MS = FREE_TRIES * MAX_WAIT_MS

/** Of how many who try to remember that. One address makes no more than 6000 in that time. */
const MAX_REMEMBERED = 10_000

interface Tries {
  /** How many in a row were wrong, or are not checked yet. */
  count: number
  /** How many of these are known to be wrong. */
  wrong: number
  /** When there can be another. */
  nextAt: number
  lastAt: number
}

/** The passwords that people type, by who types them: an account, and an address if known. */
export class PasswordTries {
  /** Whoever tried last is at the end. */
  private readonly tries = new Map<string, Tries>()

  /**
   * Notes that someone types a password, which counts as wrong until it is found to be right,
   * since many can be sent at once.
   * @throws AccountProblem if they have to wait first
   */
  begin(who: string): void {
    const now = performance.now()
    this.forgetOld(now)
    const before = this.tries.get(who) ?? { count: 0, wrong: 0, nextAt: 0 }
    if (now < before.nextAt) {
      const seconds = Math.ceil((before.nextAt - now) / 1000)
      throw new AccountProblem('Too many wrong passwords. Try again in ' +
        `${seconds === 1 ? 'a second' : `${seconds.toString()} seconds`}.`)
    }
    const count = before.count + 1
    const waitMs = count < FREE_TRIES
      ? 0
      : Math.min(FIRST_WAIT_MS * 2 ** (count - FREE_TRIES), MAX_WAIT_MS)
    this.tries.delete(who)
    this.tries.set(who, { count, wrong: before.wrong, nextAt: now + waitMs, lastAt: now })
    const [oldest] = this.tries.keys()
    if (this.tries.size > MAX_REMEMBERED) this.tries.delete(oldest)
  }

  /** Notes that a password was wrong. @returns how many were, in a row */
  wasWrong(who: string): number {
    const tries = this.tries.get(who)
    if (tries === undefined) return 0
    tries.wrong += 1
    return tries.wrong
  }

  /** Notes that a password was right. */
  wasRight(who: string): void {
    this.tries.delete(who)
  }

  private forgetOld(now: number): void {
    for (const [who, { lastAt }] of this.tries) {
      if (now - lastAt < FORGET_AFTER_MS) return
      this.tries.delete(who)
    }
  }
}
