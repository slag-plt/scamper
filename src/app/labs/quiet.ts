import type { Group } from '../../fs/labs'
import { allInWords } from '../web/in-words'

/** How long without an edit before a group is pointed out, as it may be stuck. */
const QUIET_AFTER_MS = 5 * 60_000

/** @returns whether nobody of `group` has edited anything for a while */
export function isQuiet({ editedAt, startedAt }: Group, now: Date): boolean {
  return now.getTime() - Date.parse(editedAt ?? startedAt) >= QUIET_AFTER_MS
}

/** @returns who is in `group`, as in "Ann and Ben" */
export const peopleOf = ({ people }: Group) => allInWords(people.map(({ name }) => name))

/** @returns the same with their addresses, as names can be alike: "Ann (ann@a.edu) and …" */
export const addressesOf = ({ people }: Group) =>
  allInWords(people.map(({ name, email }) => `${name} (${email})`))

/**
 * @returns which of a lab's groups may need a look, or nothing if all are busy. A group that
 *          has just started is not among them: a screen reader reads this out each time that
 *          it changes, and it would for each of thirty that begin.
 */
export function summaryOf(groups: readonly Group[], now: Date): string {
  const quiet = groups.filter((group) => isQuiet(group, now))
  const some = groups.filter(({ editedAt }) => editedAt !== null)
  return [
    sayOf('No edits in the last 5 minutes', quiet.filter((group) => some.includes(group)), some),
    sayOf('No edits yet', quiet.filter((group) => !some.includes(group)), groups),
  ].join(' ').trim()
}

/** @returns `what`, and of which groups it is true, unless that is all of several */
function sayOf(what: string, which: readonly Group[], all: readonly Group[]): string {
  if (which.length === 0) return ''
  if (which.length === all.length && all.length > 1) return `${what}.`
  return `${what}: ${which.map(peopleOf).join('; ')}.`
}
