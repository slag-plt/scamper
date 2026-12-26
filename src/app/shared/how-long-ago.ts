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
