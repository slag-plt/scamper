import type { ProjectEntry } from '../../fs/projects'

// What the list says about projects (#903). Free of the DOM, so that it tests by itself.

/** As on the server, which refuses a longer one (`server/src/api.ts`). */
export const MAX_NAME_LENGTH = 255

/** @returns why a project cannot have the name `name`, or null if it can */
export function problemWithProjectName(name: string): string | null {
  if (name === '') return 'A project needs a name.'
  return name.length > MAX_NAME_LENGTH
    ? `The name of a project can have up to ${MAX_NAME_LENGTH.toString()} characters.`
    : null
}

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

const and = new Intl.ListFormat('en', { type: 'conjunction' })

/** How many people are named before the rest are only counted. */
const MAX_NAMED = 3

/** @returns `names` as in "Ben, Cleo, and Dan", or "Ben, Cleo, Dan, and 4 others" */
export function inWords(names: readonly string[]): string {
  const more = names.length - MAX_NAMED
  // One more takes no more room than saying that there is one more.
  return and.format(more <= 1
    ? names
    : [...names.slice(0, MAX_NAMED), `${more.toString()} others`])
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
