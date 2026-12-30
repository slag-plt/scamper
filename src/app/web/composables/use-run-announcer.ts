import { ref } from 'vue'
import type { ScamperError } from '../../../lpm'
import { isNoRange } from '../../../lpm/range'

/** @returns `count` of what is called `noun`, such as "2 results" */
const counted = (count: number, noun: string) =>
  `${count.toString()} ${noun}${count === 1 ? '' : 's'}`

/** @returns where `error` is, as the end of a sentence, or nothing if that is not known */
function placeOf({ modName, range }: ScamperError): string {
  if (modName !== undefined) return ` in ${modName}`
  if (range === undefined || isNoRange(range)) return ''
  return ` on line ${range.begin.line.toString()}`
}

/**
 * @param isRun whether the program ran, rather than failing to compile
 * @returns what became of a run, such as "Ran: 5 results, 1 error on line 7"
 */
export function describeRun(
  isRun: boolean, results: number, errors: readonly ScamperError[],
): string {
  const parts = [
    ...(results > 0 ? [counted(results, 'result')] : []),
    ...(errors.length > 0
      ? [`${counted(errors.length, 'error')}${errors.length > 1 ? ', the first' : ''}${placeOf(errors[0])}`]
      : []),
  ]
  return `${isRun ? 'Ran' : 'Not run'}: ${parts.join(', ') || 'no results'}`
}

/**
 * Has a screen reader say what became of each run. The output is somewhere else on the page
 * than whoever started the run, and most runs start by themselves.
 * @param totalSends how many values the output has been given so far
 */
export function useRunAnnouncer(totalSends: () => number) {
  /** What to say, and how often something was said: the same words can be news again. */
  const said = ref({ text: '', times: 0 })
  let sendsBefore = 0
  let errors: ScamperError[] = []

  function say(text: string) {
    said.value = { text, times: said.value.times + 1 }
  }

  return {
    said,
    say,
    /** To be called as a run begins, before its first result or error. */
    begin() {
      sendsBefore = totalSends()
      errors = []
    },
    noteError(error: ScamperError) {
      errors.push(error)
    },
    /**
     * To be called once a run is over.
     * @param isAutomatic whether nobody asked for it. Then only a change is worth saying.
     */
    end(isRun: boolean, isAutomatic: boolean) {
      const text = describeRun(isRun, totalSends() - sendsBefore, errors)
      if (!isAutomatic || text !== said.value.text) say(text)
    },
    /** To be called as another file opens, whose outcome is news in any case. */
    forget() {
      said.value = { text: '', times: said.value.times }
    },
  }
}
