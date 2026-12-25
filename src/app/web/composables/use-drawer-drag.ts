import { ref } from 'vue'
import { placesFor } from '../folders'

/** Marks a drag as a file of the drawer. Not text, which the editor would take. */
const DRAG_TYPE = 'application/x-scamper-file'

/** The attribute `name` of what `event` is at, or of the nearest thing around that. */
function attributeAt(event: DragEvent, name: string): string | null {
  // What is dragged can be text, which has no `closest`.
  const at = event.target as Partial<Element> | null
  return at?.closest?.(`[${name}]`)?.getAttribute(name) ?? null
}

/** Whether files from the computer are dragged. */
function hasFiles(data: DataTransfer): boolean {
  return data.types.includes('Files')
}

/**
 * Dragging in the file drawer: one of its files, or files from the computer, onto a
 * folder (#570). A folder is what has the attribute `data-folder`, with all that is
 * inside it, and a file that can be dragged is what has `data-file`.
 */
export function useDrawerDrag(options: {
  folders: () => readonly string[]
  /** Whether nothing can be dropped for now. */
  isBusy: () => boolean
  moveFile: (filename: string, folder: string) => void
  upload: (files: readonly File[], folder: string) => void
}) {
  let dragged: string | null = null
  /** The folder that would take what is dragged now, '' being the drawer itself. */
  const dropFolder = ref<string | null>(null)

  /** @returns the folder that takes what is dragged if it is dropped here, if one does */
  function folderFor(event: DragEvent, data: DataTransfer): string | null {
    if (options.isBusy()) return null
    const folder = attributeAt(event, 'data-folder') ?? ''
    if (hasFiles(data)) return folder
    if (!data.types.includes(DRAG_TYPE) || dragged === null) return null
    const places = placesFor({ kind: 'file', name: dragged }, options.folders())
    return places.includes(folder) ? folder : null
  }

  function onDragStart(event: DragEvent): void {
    dragged = attributeAt(event, 'data-file')
    if (dragged === null || !event.dataTransfer) return
    event.dataTransfer.setData(DRAG_TYPE, dragged)
    event.dataTransfer.effectAllowed = 'move'
  }

  function onDragOver(event: DragEvent): void {
    if (!event.dataTransfer) return
    const isUpload = hasFiles(event.dataTransfer)
    dropFolder.value = folderFor(event, event.dataTransfer)
    if (dropFolder.value === null) {
      if (!isUpload) return
      // The browser would open the files.
      event.preventDefault()
      event.dataTransfer.dropEffect = 'none'
      return
    }
    // Says that it can be dropped here.
    event.preventDefault()
    event.dataTransfer.dropEffect = isUpload ? 'copy' : 'move'
  }

  function onDragLeave(event: DragEvent): void {
    // Told of each thing inside the drawer too.
    const drawer = event.currentTarget as Element
    if (!drawer.contains(event.relatedTarget as Node | null)) dropFolder.value = null
  }

  function onDrop(event: DragEvent): void {
    if (!event.dataTransfer) return
    const filename = dragged
    const folder = folderFor(event, event.dataTransfer)
    onDragEnd()
    // Text can still be dropped on the search field.
    if (folder !== null || hasFiles(event.dataTransfer)) event.preventDefault()
    if (folder === null) return
    // A copy, since the browser may empty the list once this returns.
    const files = [...event.dataTransfer.files]
    if (files.length > 0) options.upload(files, folder)
    else if (filename !== null) options.moveFile(filename, folder)
  }

  function onDragEnd(): void {
    dragged = null
    dropFolder.value = null
  }

  return { dropFolder, onDragStart, onDragOver, onDragLeave, onDrop, onDragEnd }
}
