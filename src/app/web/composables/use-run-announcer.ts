import { ref } from 'vue'
import type { ScamperError } from '../../../lpm'
import { isNoRange } from '../../../lpm/range'
import { isPlaceable, type ScamperDiagnostic } from '../../../scheme/diagnostic'
import { countProblems } from '../code-problems'

/** @returns `count` of what is called `noun`, such as "2 results" */
export const counted = (count: number, noun: string) =>
  `${count.toString()} ${noun}${count === 1 ? '' : 's'}`

/** @returns where `error` is, as the end of a sentence, or nothing if that is not known */
function placeOf({ modName, range }: ScamperError): string {
  if (modName !== undefined) return ` in ${modName}`
  if (range === undefined || isNoRange(range)) return ''
  return ` on line ${range.begin.line.toString()}`
}

/** @returns what became of a run, such as "Ran: 5 results, 1 error on line 7" */
export function describeRun(results: number, errors: readonly ScamperError[]): string {
  const parts = [
    ...(results > 0 ? [counted(results, 'result')] : []),
    ...(errors.length > 0
      ? [`${counted(errors.length, 'error')}${errors.length > 1 ? ', the first' : ''}${placeOf(errors[0])}`]
      : []),
  ]
  return `Ran: ${parts.join(', ') || 'no results'}`
}

/** @returns what the Code Problems pane shows, such as "Code Problems: 2 errors, the first on line 3" */
export function describeProblems(problems: readonly ScamperDiagnostic[]): string {
  const { errors, warnings } = countProblems(problems)
  const parts = [
    ...(errors > 0 ? [counted(errors, 'error')] : []),
    ...(warnings > 0 ? [counted(warnings, 'warning')] : []),
  ]
  const [first] = problems
  const place = isPlaceable(first) ? ` on line ${first.range.begin.line.toString()}` : ''
  return `Code Problems: ${parts.join(', ')}${problems.length > 1 && place !== '' ? ', the first' : ''}${place}`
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
    /** To be called as the output is taken away for a run. */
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
    end(isAutomatic: boolean) {
      const text = describeRun(totalSends() - sendsBefore, errors)
      if (!isAutomatic || text !== said.value.text) say(text)
    },
    /** To be called as another file opens, whose outcome is news in any case. */
    forget() {
      said.value = { text: '', times: said.value.times }
    },
  }
}
