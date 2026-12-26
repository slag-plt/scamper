import { ref } from 'vue'

import type { OpenProject } from '../../fs'
import { isHiddenName } from '../../fs/fs'
import { readStoredConfig } from './ide-config'

/*
 * What this browser remembers of each project (#903), for the reasons in `ide-config.ts`.
 * It is by file name, so it is kept apart for each project.
 */

interface ProjectPrefs {
  recentFiles: string[]
  openFolders: string[]
}

/** How many recently-opened files the File menu offers. */
const MAX_RECENT_FILES = 5

/** Where the open folders were for all files, before there were projects. */
const OLD_OPEN_FOLDERS_KEY = 'scamper.files.openFolders'

let key: string | null = null

/** The files that were opened last, the newest first. Some may be gone. */
export const recentFiles = ref<readonly string[]>([])

/** The folders that are open in the drawer, by their full names (#570). */
export const openFolders = ref<ReadonlySet<string>>(new Set<string>())

/** Has the two above be about `project` from now on. */
export function loadProjectPrefs({ id, isScratch }: Pick<OpenProject, 'id' | 'isScratch'>) {
  key = `scamper.project.${id}`
  const isNew = read(key) === null
  const prefs = isNew && isScratch ? readOldPrefs() : readProjectPrefs()
  if (isNew) store(prefs)
  recentFiles.value = prefs.recentFiles
  openFolders.value = new Set(prefs.openFolders)
}

/** Moves `filename` to the front of the recent files, unless it is an internal one (#178). */
export function noteRecentFile(filename: string): void {
  if (isHiddenName(filename)) return
  // Another tab can have opened some meanwhile.
  const others = readProjectPrefs().recentFiles.filter((name) => name !== filename)
  recentFiles.value = [filename, ...others].slice(0, MAX_RECENT_FILES)
  store({ recentFiles: [...recentFiles.value] })
}

/** Opens the folders `names`, or closes them. */
export function setFoldersOpen(names: readonly string[], open: boolean): void {
  const folders = new Set(openFolders.value)
  for (const name of names) {
    if (open) folders.add(name)
    else folders.delete(name)
  }
  openFolders.value = folders
  store({ openFolders: [...folders] })
}

function readProjectPrefs(): ProjectPrefs {
  const stored = key === null ? null : (read(key) as Partial<ProjectPrefs> | null)
  return {
    recentFiles: namesIn(stored?.recentFiles),
    openFolders: namesIn(stored?.openFolders),
  }
}

/** @returns what was kept before there were projects. Pages of older releases still do. */
function readOldPrefs(): ProjectPrefs {
  return {
    recentFiles: namesIn(readStoredConfig()?.recentFiles),
    openFolders: namesIn(read(OLD_OPEN_FOLDERS_KEY)),
  }
}

function store(changes: Partial<ProjectPrefs>): void {
  if (key === null) return
  try {
    localStorage.setItem(key, JSON.stringify({ ...readProjectPrefs(), ...changes }))
  } catch {
    // Applies for this session regardless; remembering it is a bonus.
  }
}

function read(from: string): unknown {
  try {
    return JSON.parse(localStorage.getItem(from) ?? 'null')
  } catch {
    return null // no storage, or nothing sensible in it
  }
}

function namesIn(value: unknown): string[] {
  return Array.isArray(value) ? (value as string[]) : []
}
