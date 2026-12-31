import { ref, shallowRef } from 'vue'
import { isPlaceable, type ScamperDiagnostic } from '../../scheme/diagnostic'

/**
 * What the compiler says about the open file, without running it: its errors and its
 * warnings, in the order of the code. The editor marks them, and the pane under it lists
 * them.
 */
export const codeProblems = shallowRef<readonly ScamperDiagnostic[]>([])

/** What has no place in the file comes first. */
const placeOf = (d: ScamperDiagnostic) => (isPlaceable(d) ? d.range.begin.idx : -1)

export function setCodeProblems(found: readonly ScamperDiagnostic[]): void {
  codeProblems.value = [...found].sort((a, b) => placeOf(a) - placeOf(b))
}

/** @returns how many of `problems` are errors, and how many are warnings */
export function countProblems(problems: readonly ScamperDiagnostic[]) {
  const errors = problems.filter((d) => d.severity === 'error').length
  return { errors, warnings: problems.length - errors }
}

const WANTED_KEY = 'scamper.problems.wanted'

/** Whether the pane is to open once there are problems, or was closed by hand. */
export const isPaneWanted = ref<boolean>(
  (() => {
    try {
      return localStorage.getItem(WANTED_KEY) !== 'false'
    } catch {
      return true // no storage
    }
  })(),
)

export function setPaneWanted(isWanted: boolean): void {
  isPaneWanted.value = isWanted
  try {
    localStorage.setItem(WANTED_KEY, String(isWanted))
  } catch {
    // Applies for this session regardless; remembering it is a bonus.
  }
}
