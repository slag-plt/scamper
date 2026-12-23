import {
  computed,
  ref,
  shallowReactive,
  watch,
  watchEffect,
  type ComputedRef,
  type Ref,
} from 'vue'
import type { FileEntry } from '../../../fs/fs'
import {
  hasSearchableContents,
  isSearch,
  searchFiles,
  type FileMatch,
} from '../file-search'

export interface FileSearchSource {
  /** The files in the drawer. */
  files: () => readonly FileEntry[]
  /** The name of the file in the editor, if there is one. */
  openFile: () => string | null | undefined
  /** Reads the text of the file with the given name. */
  readFile: (name: string) => Promise<string>
}

export interface FileSearch {
  /** What is in the search field. */
  readonly text: Ref<string>
  /** Whether that is anything to search for. */
  readonly active: ComputedRef<boolean>
  /** The files to list: every one of them when there is no search. */
  readonly matches: ComputedRef<FileMatch[]>
  /** Whether there are files this search has yet to look into. */
  readonly reading: ComputedRef<boolean>
  /** How many files could not be read, and so were searched by name alone. */
  readonly unread: ComputedRef<number>
  /** Reads files again in case they changed: the one named, or all of them. */
  readonly refresh: (name?: string) => void
  readonly clear: () => void
}

/**
 * The file drawer's search (#832).
 *
 * A search reads each file when it starts rather than at every key, since on a
 * server every read is a request. After that it only reads what may have
 * changed.
 */
export function useFileSearch({
  files,
  openFile,
  readFile,
}: FileSearchSource): FileSearch {
  const text = ref('')
  const active = computed(() => isSearch(text.value))

  /** What this search has read, with null for a file that could not be. */
  const contents = shallowReactive(new Map<string, string | null>())
  /** The latest read of each file that is still on its way. */
  const pending = shallowReactive(new Map<string, Promise<string | null>>())
  /** A file opened during the search, until it is known whether it matches. */
  const opened = ref<string | null>(null)

  const isListed = (name: string) => files().some((file) => file.name === name)

  /** Reads those of the files `names` that are in the drawer and have text. */
  function read(names: string[]) {
    for (const name of names) {
      if (!isListed(name) || !hasSearchableContents(name)) continue
      // One that can no longer be read keeps the text it had.
      const answer = readFile(name).catch(() => contents.get(name) ?? null)
      pending.set(name, answer)
      void answer.then((result) => {
        // A later read of the file, or the end of the search, replaces this one.
        if (pending.get(name) !== answer) return
        pending.delete(name)
        contents.set(name, result)
      })
    }
  }

  const names = () => files().map(({ name }) => name)
  const isKnown = (name: string) => contents.has(name) || pending.has(name)

  watch([active, files], () => {
    // A name that is gone may come back as another file.
    for (const name of [...contents.keys(), ...pending.keys()]) {
      if (active.value && isListed(name)) continue
      contents.delete(name)
      pending.delete(name)
    }
    if (active.value) {
      read(names().filter((name) => !isKnown(name)))
    } else {
      opened.value = null
    }
  })

  // The file left may have been edited, and the one opened replaced.
  watch(openFile, (name, left) => {
    if (!active.value) return
    opened.value = name ?? null
    read([name, left].filter((n) => n != null))
  })

  const matches = computed(() =>
    active.value
      ? searchFiles(files(), contents, text.value)
      : files().map((file) => ({ file })),
  )

  // A file just opened, such as a new one, would seem to be missing if the
  // search hid it, so that ends the search.
  watchEffect(() => {
    const name = opened.value
    if (name === null || !isListed(name) || pending.has(name)) return
    if (hasSearchableContents(name) && !contents.has(name)) return
    opened.value = null
    if (!matches.value.some(({ file }) => file.name === name)) text.value = ''
  })

  return {
    text,
    active,
    matches,
    reading: computed(() => [...pending.keys()].some((name) => !contents.has(name))),
    unread: computed(() => [...contents.values()].filter((c) => c === null).length),
    refresh: (name) => {
      if (active.value) read(name === undefined ? names() : [name])
    },
    clear: () => {
      text.value = ''
    },
  }
}
