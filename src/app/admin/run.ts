import type { Person } from '../../fs/admin'

/** Something that is done to one account after the other, such as giving each a new password. */
export interface Run {
  /** Another one for each. */
  id: number
  /** As in "Adding accounts". */
  title: string
  /** @returns what is done, for a number of accounts as in "2 accounts" */
  done: (accounts: string) => string
  /** What to say of someone if the server did not answer, so that it can be done or not. */
  unknown: string
  steps: Step[]
}

export interface Step {
  person: Person
  /**
   * Does it.
   * @param isAgain whether an earlier try had no answer, so that it can be done already
   * @returns the person's new password, or null if they keep theirs
   */
  act: (isAgain: boolean) => Promise<string | null>
}

/** @returns as in "1 file" or "2 files" */
export const counted = (count: number, thing: string): string =>
  `${count.toString()} ${thing}${count === 1 ? '' : 's'}`
