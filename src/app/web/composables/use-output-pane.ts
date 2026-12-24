import { markRaw, shallowRef, triggerRef } from 'vue'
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
   * display / batching logic
   */
  let buffer: TraceBlock[] = []
  let isFlushing = false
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
          }
          buffer = []
          // manually trigger reactivity b/c we mutated shallow ref
          triggerRef(blocks)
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

  function reset(): void {
    blocks.value = []
    sectionStack = []
    buffer = []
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
    virtualizer,
    blocks,
    display,
    scrollToBottom,
  }
}

export type OutputPaneType = Pick<
  ReturnType<typeof useOutputPane>,
  'display' | 'reset' | 'scrollToBottom'
>
