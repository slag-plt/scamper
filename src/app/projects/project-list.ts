import type { ProjectEntry } from '../../fs/projects'
import { inWords } from '../web/in-words'

// What the list says about projects (#903). Free of the DOM, so that it tests by itself.

/**
 * @returns those of `projects` whose name has `search` in it, with Scratch first, and
 *          apart from them those that were put out of the way
 */
export function listed(
  projects: readonly ProjectEntry[],
  search: string,
): { shown: ProjectEntry[]; archived: ProjectEntry[] } {
  const wanted = search.trim().toLowerCase()
  const found = projects.filter(({ name }) => name.toLowerCase().includes(wanted))
  const others = found.filter(({ isScratch }) => !isScratch)
  return {
    shown: [
      ...found.filter(({ isScratch }) => isScratch),
      ...others.filter(({ isArchived }) => !isArchived),
    ],
    archived: others.filter(({ isArchived }) => isArchived),
  }
}

/** @returns who has `project`, as in "with Ben", or "from Cleo, with Ben, view only" */
export function whoHas({ role, owner, others }: ProjectEntry): string {
  // The others begin with the owner, unless that is who asks.
  const rest = role === 'owner' ? others : others.slice(1)
  const parts = [
    ...(role === 'owner' ? [] : [`from ${owner}`]),
    ...(rest.length === 0 ? [] : [`with ${inWords(rest)}`]),
    ...(role === 'view' ? ['view only'] : []),
  ]
  return parts.length === 0 ? 'only you' : parts.join(', ')
}

const ago = new Intl.RelativeTimeFormat('en', { numeric: 'auto' })
const MINUTE = 60_000
const HOUR = 60 * MINUTE
const DAY = 24 * HOUR

/** @returns how long before `now` that was, as in "5 minutes ago", or its date */
export function howLongAgo(when: Date, now: Date): string {
  const passed = now.getTime() - when.getTime()
  if (passed < MINUTE) return 'just now'
  if (passed < HOUR) return ago.format(-Math.floor(passed / MINUTE), 'minute')
  if (passed < DAY) return ago.format(-Math.floor(passed / HOUR), 'hour')
  // By the calendar, since "yesterday" is not 47 hours ago in the morning. Rounded, since
  // some days have 23 hours.
  const days = Math.round((midnightOf(now) - midnightOf(when)) / DAY)
  return days < 30 ? ago.format(-days, 'day') : when.toLocaleDateString('en', DATE_FORMAT)
}

const DATE_FORMAT = { year: 'numeric', month: 'long', day: 'numeric' } as const

function midnightOf(time: Date): number {
  return new Date(time.getFullYear(), time.getMonth(), time.getDate()).getTime()
}
