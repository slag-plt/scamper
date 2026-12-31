import { shallowRef, watch, type Ref } from 'vue'
import type { Value } from '../../../lpm/lang'
import { equals } from '../../../lpm/util'
import type { OutputResults } from './use-output-pane'

/** What the output has that nobody has seen: its number of errors, or else other results. */
export interface OutputNews {
  readonly errors: number
}

/**
 * Keeps what is new in the output while it is out of sight, since a run that starts by
 * itself does not bring it forward.
 * @param results what the last run printed, if the output is on the page
 * @param isShown whether the output is on screen
 * @returns null if nothing is new, which means the same results as were last on screen
 */
export function useOutputNews(
  results: () => OutputResults | undefined,
  isShown: () => boolean,
): Ref<OutputNews | null> {
  const news = shallowRef<OutputNews | null>(null)
  /** The results that were last on screen. */
  let seen: readonly Value[] = []

  watch([results, isShown], ([now, shown], [, wasShown]) => {
    if (shown) {
      news.value = null
      return
    }
    if (now === undefined) return
    const { values, errors, isComplete } = now
    if (wasShown) {
      // Copied, as more may be added to them.
      seen = [...values]
      return
    }
    if (isComplete) {
      const isNew = errors > 0 || (values.length > 0 && !areSame(values, seen))
      news.value = isNew ? { errors } : null
      return
    }
    // What was new before this run stays until it is over, or the mark would flicker.
    const isMore = news.value === null
      ? errors > 0 || values.length > seen.length
      : errors > news.value.errors
    if (isMore) news.value = { errors }
  })
  return news
}

const areSame = (a: readonly Value[], b: readonly Value[]) =>
  a.length === b.length && a.every((value, i) => equals(value, b[i]))
