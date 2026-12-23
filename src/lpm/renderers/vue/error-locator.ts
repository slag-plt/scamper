import type { InjectionKey, Ref } from 'vue'
import type { Range } from '../../range'

/**
 * Leads from an error in the output to the code it is about. Provided rather
 * than passed as a prop, as FormatModeKey is, since an error is reached through
 * the generic value renderer. Absent wherever there is no such code to show: in
 * the REPL, a trace, or an embedded reading.
 */
export interface ErrorLocator {
  /** Whether the code is still what ran, so that a place in it is still right. */
  isCurrent: Ref<boolean>
  /** Marks a stretch of the code, or nothing. */
  mark: (range: Range | null) => void
  /** Selects a stretch of the code and moves to it. */
  goTo: (range: Range) => void
}

export const ErrorLocatorKey: InjectionKey<ErrorLocator> = Symbol('ErrorLocator')
