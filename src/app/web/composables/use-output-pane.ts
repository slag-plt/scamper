import { computed, markRaw, ref, shallowRef, triggerRef } from 'vue'
import type { Ref } from 'vue'
import { useVirtualizer } from '@tanstack/vue-virtual'
import { DisplayCallbacks, TraceBlock, VueDisplay } from '../../../lpm/output/vue'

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

  /** Whether there is anything but the source, which can be hidden. */
  const hasValues = ref(false)

  /**
   * display / batching logic
   */
  let buffer: TraceBlock[] = []
  let isFlushing = false
  let isSettled = true
  let sectionStack: string[] = []

  function scheduleFlush() {
    if (!isFlushing) {
      isFlushing = true
      requestAnimationFrame(() => {
        if (buffer.length > 0) {
          // push items sequentially to avoid max call stack size exceptions
          // and expensive spread operator usage
          for (const block of buffer) {
            blocks.value.push(block)
            if (block.source === undefined) hasValues.value = true
          }
          buffer = []
          // manually trigger reactivity b/c we mutated shallow ref
          triggerRef(blocks)
        }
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
    if (!keepsPlace) hasValues.value = false
    blocks.value = []
    sectionStack = []
    buffer = []
  }

  /** Says that everything has been shown again, for now. */
  function settle(): void {
    isSettled = true
    scheduleFlush()
  }

  function scrollToBottom(): void {
    if (scrollEl.value) {
      scrollEl.value.scrollTo(0, scrollEl.value.scrollHeight)
    }
  }

  /** Scrolls by `distance`, unless the output is at its top, where it is to stay. */
  function scrollBy(distance: number): void {
    if (scrollEl.value && scrollEl.value.scrollTop > 0) scrollEl.value.scrollTop += distance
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
    scrollBy,
  }
}

export type OutputPaneType = Pick<
  ReturnType<typeof useOutputPane>,
  'display' | 'reset' | 'settle' | 'scrollToBottom' | 'scrollBy'
>
