import { ref, shallowRef, type Ref, type ShallowRef } from 'vue'

/** The most entries kept. */
const MAX_ENTRIES = 1000

/** The text of one value that a program probed. */
export interface DebugEntry {
  id: number
  text: string
}

export interface DebugConsole {
  /** Whether the panel is open. */
  readonly isOpen: Readonly<Ref<boolean>>
  /** The latest entries, oldest first. Kept while the panel is closed, too. */
  readonly entries: Readonly<ShallowRef<DebugEntry[]>>
  /** Adds an entry, and opens the panel unless it was closed on this file. */
  print: (text: string) => void
  /** Takes the entries away, as each run does. */
  clear: () => void
  /** Clears the console for another file, which may open the panel again. */
  forget: () => void
  open: () => void
  close: () => void
}

/**
 * The Debug Console's state: what `probe` has printed since the last run began
 * (#784).
 *
 * @param onAutoOpen called when printing opens the panel.
 */
export function useDebugConsole(onAutoOpen: () => void): DebugConsole {
  const isOpen = ref(false)
  const entries = shallowRef<DebugEntry[]>([])
  let wasClosed = false
  let nextId = 0

  // A loop can probe thousands of values between two frames, so they are drawn
  // together, as the output pane's are. Opening waits for that too: a renderer
  // of the program's may be what probes, in the middle of drawing the output.
  let waiting: DebugEntry[] = []
  let isFlushing = false
  const flush = () => {
    isFlushing = false
    entries.value = [...entries.value, ...waiting].slice(-MAX_ENTRIES)
    waiting = []
    if (entries.value.length > 0 && !isOpen.value && !wasClosed) {
      isOpen.value = true
      onAutoOpen()
    }
  }

  const clear = () => {
    entries.value = []
    waiting = []
  }

  return {
    isOpen,
    entries,
    print: (text) => {
      waiting.push({ id: nextId++, text })
      if (waiting.length > 2 * MAX_ENTRIES) waiting = waiting.slice(-MAX_ENTRIES)
      if (!isFlushing) {
        isFlushing = true
        requestAnimationFrame(flush)
      }
    },
    clear,
    forget: () => {
      clear()
      wasClosed = false
    },
    open: () => {
      isOpen.value = true
    },
    close: () => {
      isOpen.value = false
      wasClosed = true
    },
  }
}
