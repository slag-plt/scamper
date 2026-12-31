import { onScopeDispose, readonly, ref, watch, type Ref } from 'vue'
import {
  codeProblems,
  isPaneWanted,
  setPaneWanted,
} from '../code-problems'
import { isPlaceable, type ScamperDiagnostic } from '../../../scheme/diagnostic'

/**
 * How long nobody has typed before the pane opens, if all that is wrong is where the
 * cursor is. The analysis comes half a second after the last key, and starts this.
 */
export const QUIET_MS = 2500

export interface CodeProblemsHooks {
  /** The line of the cursor, counted from 1. */
  cursorLine: Readonly<Ref<number>>
  /** Opens or closes the pane by calling `change`, without losing sight of the cursor. */
  resize: (change: () => void) => void
  /** Called as the pane opens by itself, or for someone who has pressed Run. */
  onShown: (problems: readonly ScamperDiagnostic[]) => void
}

/**
 * When the Code Problems pane is open. It opens by itself, but not over code that
 * someone is in the middle of typing, and closes once there are no problems.
 */
export function useCodeProblems({ cursorLine, resize, onShown }: CodeProblemsHooks) {
  const isOpen = ref(false)
  let timer: ReturnType<typeof setTimeout> | undefined

  function stopWaiting() {
    clearTimeout(timer)
    timer = undefined
  }

  function setOpen(open: boolean) {
    stopWaiting()
    if (isOpen.value === open) return
    resize(() => { isOpen.value = open })
  }

  function show() {
    setOpen(true)
    onShown(codeProblems.value)
  }

  /** Whether `d` is where someone may still be typing. */
  const isAtCursor = (d: ScamperDiagnostic) =>
    isPlaceable(d) &&
    d.range.begin.line <= cursorLine.value && cursorLine.value <= d.range.end.line

  watch([codeProblems, cursorLine], () => {
    if (codeProblems.value.length === 0) setOpen(false)
    else if (isOpen.value || !isPaneWanted.value) return
    else if (!codeProblems.value.every(isAtCursor)) show()
    else timer ??= setTimeout(show, QUIET_MS)
  }, { flush: 'post' })

  onScopeDispose(stopWaiting)

  return {
    isOpen: readonly(isOpen),
    /** Opens or closes it by hand. It then stays closed until someone asks for it. */
    toggle() {
      setPaneWanted(!isOpen.value)
      setOpen(!isOpen.value)
    },
    /** Starts the wait anew, as someone is typing. */
    noteEdit: stopWaiting,
    /** Opens it for someone who has run code that does not compile. */
    showForRun() {
      if (codeProblems.value.length === 0) return
      setPaneWanted(true)
      show()
    },
  }
}
