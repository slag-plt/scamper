import type { LogPart, LogQuery } from '../../fs/admin'
import { adminPageWith } from '../web/page-project'
import { GROUPS, kindsOf } from './sentences'

// Which entries the log shows, all of which its address says.

export interface LogView {
  /** One of the `GROUPS`, or nothing for all of them. */
  about: string
  /** The id of whoever did it, or whom it is about, or nothing for anyone. */
  person: string
  /** One of the `PERIODS`. */
  days: string
}

/** How many days the log can go back, today being the first, and what that is called. */
export const PERIODS = [
  ['', 'Any time'], ['1', 'Today'], ['7', 'Last 7 days'], ['30', 'Last 30 days'],
] as const

const PAGE = 'page'
const LOG = 'log'

/** @returns the address of the log for `view` */
export function logPageWith(view: Partial<LogView>): string {
  const its = Object.entries(view).filter(([, value]) => value !== '')
  return `${adminPageWith(null)}?${new URLSearchParams([[PAGE, LOG], ...its]).toString()}`
}

const parameters = () => new URLSearchParams(window.location.search)

export const isLogInAddress = (): boolean => parameters().get(PAGE) === LOG

export function logViewInAddress(): LogView {
  const [about, person, days] =
    ['about', 'person', 'days'].map((name) => parameters().get(name) ?? '')
  return {
    about: GROUPS.some((group) => group === about) ? about : '',
    person,
    days: PERIODS.some(([period]) => period === days) ? days : '',
  }
}

/** @returns what to ask the server for */
export function queryFor({ about, person, days }: LogView, now: Date): LogQuery {
  const group = GROUPS.find((each) => each === about)
  const since = new Date(now.getFullYear(), now.getMonth(), now.getDate() + 1 - Number(days))
  return {
    kinds: group && kindsOf(group),
    person: person === '' ? undefined : person,
    since: days === '' ? undefined : since.toISOString(),
  }
}

/**
 * @param shown what the page has, also of what one has asked for more of
 * @returns that with `newest` instead of what is as new, or `newest` alone if there can be
 *          something between the two
 */
export function renewed(shown: LogPart, newest: LogPart): LogPart {
  // Which is all there is. Something shown can be too old by now, as after midnight.
  if (!newest.hasMore) return newest
  const last = shown.entries.findIndex(({ id }) => id === newest.entries.at(-1)?.id)
  const older = last === -1 ? [] : shown.entries.slice(last + 1)
  return older.length === 0
    ? newest
    : { entries: [...newest.entries, ...older], hasMore: shown.hasMore }
}
