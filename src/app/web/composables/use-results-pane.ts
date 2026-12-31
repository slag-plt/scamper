import { ErrorChannel, OutputChannel } from '../../../lpm'
import type { OutputResults } from './use-output-pane'

/**
 * Public interface of ResultsPane.vue exposed via defineExpose.
 * Only the genuinely imperative operations are included; isDirty and
 * isTracing are props threaded from IdeApp (isTracing from session state).
 * Template refs to a child component receive Vue's public instance from
 * getComponentPublicInstance(), which (when defineExpose was used) is an
 * exposeProxy whose target is proxyRefs(exposed). Property reads on that
 * proxy run unref() on each value, so exposed computed refs unwrap to
 * VueDisplay | undefined in both template and parent script (e.g.
 * resultsRef.value.display), not a ComputedRef instance.
 */
export interface ResultsPaneType {
  /** @param options.keepsPlace whether to stay scrolled, as the same file runs again */
  reset(options?: { keepsPlace?: boolean }): void
  /** Says that the run is over which that was for. */
  settle(): void
  scrollToBottom(): void
  readonly display: (OutputChannel & ErrorChannel) | undefined
  /** What the last run printed. */
  readonly results: OutputResults | undefined
}
