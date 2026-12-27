import type { Awareness } from 'y-protocols/awareness'
import { onUnmounted, ref, shallowRef, watch, type Ref } from 'vue'
import * as Y from 'yjs'

import { projectUrl } from '../../fs'
import { isBinaryName, isHiddenName } from '../../fs/fs'
import type { Group } from '../../fs/labs'
import ServerFileSystem from '../../fs/server'
import { ANSWER_TIMEOUT_MS } from '../../fs/unreachable'
import type { Person } from '../../live/person'
import { editTo, textIn } from '../../live/text'
import { documentOf, OPEN_WITHIN_MS, within } from '../web/live-files'
import { oneAtATime } from '../web/turns'
import { firstOf, type LabChannel } from './use-watched-file'
import { WatchedFile } from './watched-file'

/** A file that the preview shows. */
export interface PreviewedFile {
  readonly name: Ref<string>
  readonly text: Y.Text
  /** Who has it open, and where they are in it. */
  readonly people: Ref<readonly Person[]>
  readonly awareness: Awareness | null
}

/** A file as it was last saved, where it cannot be watched. */
class SavedFile implements PreviewedFile {
  readonly name: Ref<string>
  readonly text = textIn(new Y.Doc())
  readonly people = ref([])
  readonly awareness = null

  constructor(name: string) {
    this.name = ref(name)
  }
}

/** @returns the answer to a question, or @throws Error if there is none for too long */
async function answered<T>(question: Promise<T>): Promise<T> {
  const answer = await within(ANSWER_TIMEOUT_MS, question.then((it) => ({ it })))
  if (answer === undefined) throw new Error('The server does not answer.')
  return answer.it
}

/**
 * The files of a group, and one of them to look at (#904): the one that they last edited,
 * until one chooses another. It looks again whenever the page has asked for the groups.
 * @param isLive whether there is a live connection, or at least hope for one
 */
export function usePreviewedFile(
  group: () => Group,
  isLive: () => boolean,
  { socket, serverUrl }: LabChannel,
) {
  const names = ref<string[]>([])
  /** The one that is chosen, which follows when it gets another name. */
  const chosen = ref<string | null>(null)
  const file = shallowRef<WatchedFile | SavedFile | null>(null)
  /** Why it is not shown, if it is not. */
  const note = ref('Opening…')
  let opening: WatchedFile | null = null
  let isDone = false

  /** Shows `next`, or else `why` there is nothing to show. */
  function show(next: WatchedFile | SavedFile | null, why = '') {
    if (file.value instanceof WatchedFile) file.value.close()
    file.value = next
    note.value = why
  }

  const look = oneAtATime(async () => {
    try {
      await find()
    } catch {
      if (file.value === null) show(null, 'This cannot be shown at the moment.')
    }
  })

  async function find() {
    const { id, file: edited } = group()
    const fs = ServerFileSystem.create(projectUrl(serverUrl, { id }))
    names.value = (await answered(fs.getFileList()))
      .map(({ name }) => name).filter((name) => !isHiddenName(name))
      .sort((a, b) => a.localeCompare(b))
    chosen.value ??= edited ?? firstOf(names.value) ?? names.value.at(0) ?? null
    const name = chosen.value
    // Also if it has just been given a name that is not in the list yet.
    if (isLive() && file.value instanceof WatchedFile && !file.value.isOver.value) return
    if (name === null) show(null, 'No files')
    else if (!names.value.includes(name)) show(null, `${name} is not here any more.`)
    else if (isBinaryName(name)) show(null, `${name} is not text. Open to Edit shows what it is.`)
    else if (!isLive() || !(await watchLive(id, name))) await load(fs, name)
  }

  /** @returns whether the file `name` can be watched, or is not wanted any more */
  async function watchLive(id: string, name: string): Promise<boolean> {
    const found = await answered(documentOf(serverUrl, { id }, name))
    if (isDone || chosen.value !== name) return true
    if (typeof found !== 'object') return false
    opening = new WatchedFile(found.docId, name, socket)
    const isOpen = await within(OPEN_WITHIN_MS, opening.ready) === 'ready'
    if (isOpen) show(opening)
    else opening.close()
    opening = null
    return isOpen
  }

  async function load(fs: ServerFileSystem, name: string) {
    const contents = await answered(fs.loadFile(name))
    if (chosen.value !== name) return
    if (!(file.value instanceof SavedFile && file.value.name.value === name)) {
      show(new SavedFile(name))
    }
    if (file.value !== null) editTo(file.value.text, contents)
  }

  function choose(name: string) {
    if (name === chosen.value) return
    chosen.value = name
    show(null, 'Opening…')
    // Or it would wait for that one first.
    opening?.close()
    void look()
  }

  watch(() => file.value?.name.value, (name) => { if (name !== undefined) chosen.value = name })
  watch([group, isLive], () => { void look() }, { immediate: true })
  onUnmounted(() => {
    isDone = true
    opening?.close()
    show(null)
  })

  return { names, chosen, file, note, choose }
}
