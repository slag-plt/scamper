import { formatSnapshotDay, formatSnapshotTime } from '../../history/history'

/** What a list that is in the order of time has of one day. */
export interface Day {
  /** Its heading, as in "Today" or "Aug 7". */
  name: string
  /** Which of the times are on it. */
  indices: number[]
}

/** @returns the days that `times` are on, in the same order, as seen from `now` */
export function daysOf(times: readonly string[], now: Date): Day[] {
  const dayOf = times.map((time) => formatSnapshotDay(time, now))
  return [...new Set(dayOf)].map((name) => ({
    name,
    indices: [...dayOf.keys()].filter((index) => dayOf[index] === name),
  }))
}

/** @returns the time of day, as in "2:04pm", for what is under the heading of its day */
export const clockOf = (time: string): string => formatSnapshotTime(time, new Date(time))
