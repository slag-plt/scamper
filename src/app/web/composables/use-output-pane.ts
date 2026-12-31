import { computed, markRaw, ref, shallowRef, triggerRef, watch } from 'vue'
import type { Ref } from 'vue'
import { useVirtualizer } from '@tanstack/vue-virtual'
import { ScamperError } from '../../../lpm/error'
import type { Value } from '../../../lpm/lang'
import { DisplayCallbacks, TraceBlock, VueDisplay } from '../../../lpm/output/vue'

/** What a run has printed so far. */
export interface OutputResults {
  /** What it displayed and reported. More may be added while it is not complete. */
  readonly values: readonly Value[]
  /** How many of them are errors. */
  readonly errors: number
  /** Whether the run is over. */
  readonly isComplete: boolean
}

/** Whether `value` is an error, which the note that someone stopped the run is not. */
const isError = (value: Value) =>
  value instanceof Error && !(value instanceof ScamperError && value.phase === 'Stopped')

/** How much of the last result has to be in view for it to count as seen, in pixels. */
const SEEN_HEIGHT = 20

/** How many frames it may take until what was scrolled to is drawn. */
const FRAMES_TO_DRAW = 10

export function useOutputPane(scrollEl: Ref<HTMLDivElement | null>) {
  // prevent Vue from making blocks deeply reactive
  const blocks = shallowRef<TraceBlock[]>([])

  /**
   * virtualizer setup
   */
  const virtualizer = useVirtualizer({
    get count() {
      return blocks.value.length
    },
    getScrollElement: () => scrollEl.value,
    estimateSize: () => 50,
    overscan: 40,
  })

  /**
   * What the height was before the run that is going on, or 0. The pane keeps it until the
   * run is over: a pane that gets lower than where it is scrolled to goes back to the top.
   */
  const heldHeight = ref(0)
  const height = computed(() => Math.max(heldHeight.value, virtualizer.value.getTotalSize()))

  const results = shallowRef<OutputResults>({ values: [], errors: 0, isComplete: true })
  /** Where in `blocks` the last result is, and the first error. */
  let lastResult: number | undefined
  let firstError: number | undefined

  /** Whether there is anything but the source, which can be hidden. */
  const hasValues = ref(false)

  /**
   * display / batching logic
   */
  let buffer: TraceBlock[] = []
  let isFlushing = false
  let isSettled = true
  let sectionStack: string[] = []
  // What `results` is made of, once per flush.
  let values: Value[] = []
  let errors = 0

  function addResult(value: Value, index: number) {
    values.push(value)
    lastResult = index
    if (!isError(value)) return
    errors++
    firstError ??= index
  }

  function scheduleFlush() {
    if (!isFlushing) {
      isFlushing = true
      requestAnimationFrame(() => {
        if (buffer.length > 0) {
          // push items sequentially to avoid max call stack size exceptions
          // and expensive spread operator usage
          for (const block of buffer) {
            if (block.source === undefined) hasValues.value = true
            if ('value' in block) addResult(block.value, blocks.value.length)
            blocks.value.push(block)
          }
          buffer = []
          // manually trigger reactivity b/c we mutated shallow ref
          triggerRef(blocks)
        }
        results.value = { values, errors, isComplete: isSettled }
        if (isSettled) {
          heldHeight.value = 0
          hasValues.value = blocks.value.some((block) => block.source === undefined)
        }
        isFlushing = false
      })
    }
  }

  const displayInput: DisplayCallbacks = {
    StartSectionCallback: (...attrs) => {
      const section = attrs[0]
      sectionStack.push(section)
      buffer.push({ attrs: [section, `${section}-top`] })
      scheduleFlush()
    },
    EndSectionCallback: () => {
      const section = sectionStack.pop()
      if (section) {
        buffer.push({ attrs: [section, `${section}-bottom`] })
      }
      scheduleFlush()
    },
    SourceCallback: (source) => {
      // Its own block, ahead of the statement's output, rather than an
      // attribute of the first value: a statement can produce many blocks (a
      // traced run emits one per reduction) and they share the one caption.
      //
      // Emitted for every statement, including ones that print nothing. That
      // is the point of the interleaved view -- it shows which code produced
      // which output, and a `define` with nothing under it says that statement
      // ran and produced nothing. See output-pane-captions.test.ts.
      buffer.push({ attrs: ['source-caption'], source })
      scheduleFlush()
    },
    SendCallback: (value, program) => {
      const section =
        sectionStack.length > 0 ? sectionStack[sectionStack.length - 1] : 'base'
      buffer.push({
        attrs: [`${section}-item`],
        // mark the object as raw to prevent deep reactivity proxying of complex ASTs
        value:
          typeof value === 'object' && value !== null ? markRaw(value) : value,
        program,
      })
      scheduleFlush()
    },
  }

  /** @param options.keepsPlace whether the same is about to be shown again, more or less */
  function reset({ keepsPlace = false }: { keepsPlace?: boolean } = {}): void {
    // The last run can have been stopped before it had shown everything again.
    heldHeight.value = keepsPlace ? height.value : 0
    isSettled = !keepsPlace
    if (!keepsPlace) {
      hasValues.value = false
      seen.value = null
    }
    blocks.value = []
    values = []
    errors = 0
    lastResult = undefined
    firstError = undefined
    results.value = { values, errors, isComplete: isSettled }
    sectionStack = []
    buffer = []
  }

  /** Says that everything has been shown again, for now. */
  function settle(): void {
    isSettled = true
    scheduleFlush()
  }

  /** Whether the last result is on screen, or there is none. */
  const isLastInView = computed(() => {
    if (results.value.values.length === 0 || lastResult === undefined) return true
    const { scrollOffset, scrollRect, measurementsCache } = virtualizer.value
    const height = scrollRect?.height ?? 0
    // Not measured yet, as it has only just arrived.
    const start = measurementsCache.at(lastResult)?.start
    return height > 0 && start !== undefined &&
      start + SEEN_HEIGHT <= (scrollOffset ?? 0) + height
  })

  /**
   * How many results anyone can know of: as many as there were when the last one was in
   * view, or when the first run was over. Null before that.
   */
  const seen = ref<number | null>(null)

  watch([isLastInView, results], ([isInView, { values, isComplete }]) => {
    const count = values.length
    if (seen.value === null) {
      if (isComplete && count > 0) seen.value = count
    } else if (isInView) {
      // While the program runs again, there are fewer than there will be.
      seen.value = isComplete ? count : Math.max(seen.value, count)
    } else if (isComplete) {
      seen.value = Math.min(seen.value, count)
    }
  }, { flush: 'post' })

  /** Whether there are results below what is in view that nobody has scrolled to yet. */
  const hasNewBelow = computed(() =>
    seen.value !== null && results.value.values.length > seen.value && !isLastInView.value)

  /** Scrolls to the block at `index`, and to the source above it if there is some. */
  function goTo(index: number): void {
    const hasSource = index > 0 && blocks.value[index - 1].source !== undefined
    virtualizer.value.scrollToIndex(hasSource ? index - 1 : index, { align: 'start' })
  }

  /** Goes to the last result. */
  function goToLast(): void {
    if (lastResult !== undefined) goTo(lastResult)
    // The button that asked for this is about to go away, so the focus comes here. Not
    // for good, as browsers leave out what has a -1 when Tab goes to what can be scrolled.
    const el = scrollEl.value
    if (el === null) return
    el.tabIndex = -1
    el.addEventListener('blur', () => { el.removeAttribute('tabindex') }, { once: true })
    el.focus({ preventScroll: true })
  }

  /** Goes to the first error, and focuses it, so that the editor marks its code. */
  async function goToFirstError(): Promise<void> {
    if (firstError === undefined) return
    const selector = `[data-index="${firstError.toString()}"] .error`
    goTo(firstError)
    for (let frame = 0; frame < FRAMES_TO_DRAW; frame++) {
      const error = scrollEl.value?.querySelector<HTMLElement>(selector)
      if (error) {
        error.focus({ preventScroll: true })
        return
      }
      await new Promise(requestAnimationFrame)
    }
  }

  function scrollToBottom(): void {
    if (scrollEl.value) {
      scrollEl.value.scrollTo(0, scrollEl.value.scrollHeight)
    }
  }

  const display = new VueDisplay(displayInput)

  return {
    displayInput,
    reset,
    settle,
    height,
    hasValues,
    virtualizer,
    blocks,
    display,
    scrollToBottom,
    results,
    hasNewBelow,
    goToLast,
    goToFirstError,
  }
}

export type OutputPaneType = Pick<
  ReturnType<typeof useOutputPane>,
  'display' | 'reset' | 'settle' | 'scrollToBottom' | 'goToFirstError'
> & {
  // Unwrapped by defineExpose.
  readonly results: OutputResults
}
