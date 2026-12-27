import { onUnmounted, ref, shallowRef, watch } from 'vue'

import { projectUrl } from '../../fs'
import type { Group } from '../../fs/labs'
import ServerFileSystem from '../../fs/server'
import { ANSWER_TIMEOUT_MS, isUnreachable } from '../../fs/unreachable'
import { isDocumentName } from '../../live/text'
import { answered, firstOf } from '../shared/use-previewed-file'
import type { LiveSocket } from '../web/live-document'
import { documentOf, OPEN_WITHIN_MS, within } from '../web/live-files'
import { oneAtATime } from '../web/turns'
import { WatchedFile } from './watched-file'

const NOT_NOW = 'This cannot be shown at the moment.'

interface Found {
  docId: string
  name: string
}

/** The connection of the page of a lab. */
export interface LabChannel {
  socket: LiveSocket
  /** The address of the server's API. */
  serverUrl: string
}

/**
 * Watches the file that a group last edited (#904), or before that the first program of its
 * project. It looks again whenever the page has asked for the groups, so whatever goes
 * wrong is tried again as well.
 */
export function useWatchedFile(group: () => Group, { socket, serverUrl }: LabChannel) {
  /** What is shown, which stays while it is not known what else to show. */
  const file = shallowRef<WatchedFile | null>(null)
  /** Why there is none. */
  const note = ref('Opening…')
  let next: WatchedFile | null = null
  let isDone = false

  /** Shows `now`, or else `why` there is nothing to show. */
  function show(now: WatchedFile | null, why = '') {
    file.value?.close()
    file.value = now
    note.value = why
  }

  const look = oneAtATime(async () => {
    try {
      // Or it would never look again if something takes the question and does not answer.
      const found = await within(ANSWER_TIMEOUT_MS, findDocument())
      if (found === undefined) note.value = NOT_NOW
      else if ('why' in found) show(null, found.why)
      else if (found.docId !== file.value?.docId || file.value.isOver.value) await open(found)
    } catch (e) {
      // The page says that itself.
      if (!isUnreachable(e)) note.value = NOT_NOW
    }
  })

  /** @returns the document to watch, or why there is none */
  async function findDocument(): Promise<Found | { why: string }> {
    const { id, file: edited, doc } = group()
    if (edited !== null && doc !== null) return { docId: doc, name: edited }
    const shown = file.value
    const isText = edited !== null && isDocumentName(edited)
    if (!isText && shown !== null && !shown.isOver.value) {
      return { docId: shown.docId, name: shown.name.value }
    }
    const name = isText ? edited : firstOf(await namesIn(id))
    if (name === undefined) return { why: 'No files' }
    const answer = await documentOf(serverUrl, { id }, name)
    // It is no text, or it was deleted just now.
    if (answer === undefined || answer === 'not-a-document') {
      return { why: `${name} cannot be shown.` }
    }
    return { docId: answer.docId, name }
  }

  const namesIn = async (id: string) =>
    (await ServerFileSystem.create(projectUrl(serverUrl, { id })).getFileList())
      .map(({ name }) => name)

  async function open({ docId, name }: Found) {
    // The tile can be gone by now.
    if (isDone) return
    next = new WatchedFile(docId, name, socket)
    const how = await within(OPEN_WITHIN_MS, next.ready)
    if (how === 'ready') show(next)
    else {
      next.close()
      note.value = NOT_NOW
    }
    next = null
  }

  watch(group, () => { void look() }, { immediate: true })
  onUnmounted(() => {
    isDone = true
    next?.close()
    file.value?.close()
  })

  return { file, note }
}

/**
 * Opens the file `name` of the project `id` to watch it.
 * @param signal says that nobody wants it any more
 * @returns undefined if that cannot be, or not at the moment
 */
export async function watchFile(
  { socket, serverUrl }: LabChannel,
  id: string,
  name: string,
  signal: AbortSignal,
): Promise<WatchedFile | undefined> {
  const found = await answered(documentOf(serverUrl, { id }, name))
  if (signal.aborted || typeof found !== 'object') return undefined
  const file = new WatchedFile(found.docId, name, socket)
  // At once, and not only when it is open.
  const giveUp = () => { file.close() }
  signal.addEventListener('abort', giveUp)
  const isOpen = await within(OPEN_WITHIN_MS, file.ready) === 'ready'
  signal.removeEventListener('abort', giveUp)
  if (isOpen) return file
  file.close()
  return undefined
}
