import type { Awareness } from 'y-protocols/awareness'
import { onUnmounted, ref, shallowRef, watch, type Ref } from 'vue'
import * as Y from 'yjs'

import { fileKindOf, isBinaryName, isHiddenName, type FS } from '../../fs/fs'
import { ANSWER_TIMEOUT_MS, ServerUnreachableError } from '../../fs/unreachable'
import type { Person } from '../../live/person'
import { editTo, isDocumentName, textIn } from '../../live/text'
import { isInside, visibleFolders } from '../web/folders'
import { within } from '../web/live-files'
import { oneAtATime } from '../web/turns'

/** A file that one looks at. */
export interface PreviewedFile {
  readonly name: Ref<string>
  readonly text: Y.Text
  /** Who has it open, and where they are in it. */
  readonly people: Ref<readonly Person[]>
  readonly awareness: Awareness | null
  /** Whether nothing keeps the text up to date. */
  readonly isOver: Ref<boolean>
  close: () => void
}

/** A file as it was last saved. */
class SavedFile implements PreviewedFile {
  readonly name: Ref<string>
  readonly text = textIn(new Y.Doc())
  readonly people = ref([])
  readonly awareness = null
  readonly isOver = ref(true)

  constructor(name: string) {
    this.name = ref(name)
  }

  close(): void {
    // There is nothing to let go of.
  }
}

/** What `usePreviewedFile` needs to know. */
interface PreviewOptions {
  /** @returns the files as they are saved */
  files: () => Pick<FS, 'getFileList' | 'loadFile'>
  /** @returns the one to begin with, if that is known */
  first?: () => string | null
  /** What to say of a file that is not text, after its name and that. */
  ifNotText: string
  /** @returns whether there is a live connection, or at least hope for one */
  isLive?: () => boolean
  /**
   * Opens a file to follow what others type.
   * @param signal says that nobody wants it any more
   * @returns undefined if it cannot be, and is shown as it was saved then
   */
  follow?: (name: string, signal: AbortSignal) => Promise<PreviewedFile | undefined>
  /** Called if a file that one chooses cannot be shown, for a page that does not ask again. */
  onFailure?: () => void
}

/** @returns the answer to a question, or @throws ServerUnreachableError without one in time */
export async function answered<T>(question: Promise<T>): Promise<T> {
  const answer = await within(ANSWER_TIMEOUT_MS, question.then((it) => ({ it })))
  if (answer === undefined) throw new ServerUnreachableError()
  return answer.it
}

/** @returns the first program among `names`, or else the first file of text, if any */
export function firstOf(names: readonly string[]): string | undefined {
  const texts = names.filter(isDocumentName).sort((a, b) => a.localeCompare(b))
  return texts.find((name) => fileKindOf(name) === 'scamper') ?? texts.at(0)
}

/**
 * The files of a project, and one of them to look at, until one chooses another. Whoever
 * uses it calls `look` at first, and whenever there can be something new.
 */
export function usePreviewedFile(
  { files, first, ifNotText, isLive = () => false, follow, onFailure }: PreviewOptions,
) {
  const names = ref<string[]>([])
  /** The folders in which none of them is. */
  const emptyFolders = ref<string[]>([])
  /** The one that is chosen, which follows when it gets another name. */
  const chosen = ref<string | null>(null)
  const file = shallowRef<PreviewedFile | null>(null)
  /** Why it is not shown, if it is not. */
  const note = ref('Opening…')
  /** Ends once another file is wanted, or none. */
  let wanted = new AbortController()

  /** Shows `next`, or else `why` there is nothing to show. */
  function show(next: PreviewedFile | null, why = '') {
    if (file.value !== next) file.value?.close()
    file.value = next
    note.value = why
  }

  /** Asks for the files, and the one to show. @throws what there is instead of an answer */
  const look = oneAtATime(async () => {
    const { signal } = wanted
    try {
      // Or whoever chooses another one would wait for this one first.
      await Promise.race([find(signal), new Promise((resolve) => { signal.onabort = resolve })])
    } catch (e) {
      if (file.value === null) show(null, 'This cannot be shown at the moment.')
      throw e
    }
  })

  async function find(signal: AbortSignal) {
    const saved = files()
    const listed = await answered(saved.getFileList())
    if (signal.aborted) return
    names.value = listed
      .map(({ name }) => name).filter((name) => !isHiddenName(name))
      .sort((a, b) => a.localeCompare(b))
    emptyFolders.value = visibleFolders(listed)
      .filter((folder) => !names.value.some((name) => isInside(name, folder)))
    chosen.value ??= first?.() ?? firstOf(names.value) ?? names.value.at(0) ?? null
    const name = chosen.value
    // Also if it has just been given a name that is not in the list yet.
    if (isLive() && file.value?.isOver.value === false) return
    if (name === null) show(null, 'No files')
    else if (!names.value.includes(name)) show(null, `${name} is not here any more.`)
    else if (isBinaryName(name)) show(null, `${name} is not text. ${ifNotText}`)
    else await open(saved, name, signal)
  }

  async function open(saved: Pick<FS, 'loadFile'>, name: string, signal: AbortSignal) {
    const isWanted = () => !signal.aborted
    const followed = isLive() ? await follow?.(name, signal) : undefined
    if (followed !== undefined) {
      if (isWanted()) show(followed)
      else followed.close()
      return
    }
    if (!isWanted()) return
    const contents = await answered(saved.loadFile(name))
    if (!isWanted()) return
    const shown = file.value instanceof SavedFile && file.value.name.value === name
      ? file.value
      : new SavedFile(name)
    show(shown)
    editTo(shown.text, contents)
  }

  /** Shows the file `name`, or tries that again. */
  function choose(name: string) {
    if (name === chosen.value && file.value !== null) return
    chosen.value = name
    show(null, 'Opening…')
    wanted.abort()
    wanted = new AbortController()
    look().catch(() => { onFailure?.() })
  }

  watch(() => file.value?.name.value, (name) => { if (name !== undefined) chosen.value = name })
  onUnmounted(() => {
    wanted.abort()
    show(null)
  })

  return { names, emptyFolders, chosen, file, note, choose, look }
}

/**
 * @param place where in a file somebody edited it last, as `Group` has it
 * @returns how far into `text` that is now, or null if it is not in this text
 */
export function indexOf(place: string, text: Y.Text): number | null {
  if (text.doc === null) return null
  const position = Y.createRelativePositionFromJSON(JSON.parse(place))
  return Y.createAbsolutePositionFromRelativePosition(position, text.doc)?.index ?? null
}
