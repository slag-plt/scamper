
import type { FS } from './fs'
import type { Backend, OpenProject } from './backend'
import type { History } from '../history/history'
import { FlatFileHistory } from '../history/flat-file'
import { ServerHistory } from '../history/server'
import OPFSFileSystem from './opfs'
import ServerFileSystem from './server'

export type { FS as t } from './fs'
export type { Backend, OpenProject } from './backend'
export type { Projects } from './projects'

let current: Backend | undefined = undefined

/**
 * @returns `fs` paired with the history layout that suits a file system whose
 *          files are just files -- OPFS, a directory on disk, a test double.
 *          Not for `ServerFileSystem`, which keeps history in its database
 *          rather than in `.{filename}.history` blobs.
 */
export function localBackend(fs: FS, project?: OpenProject): Backend {
  return { fs, history: new FlatFileHistory(fs), project }
}

/**
 * @returns a `ServerFileSystem` paired with the history that belongs with it --
 *          one row per snapshot in the server's database, rather than `.history`
 *          blobs written back into the storage the server itself provides.
 * @param baseUrl the API root the deployment advertises, e.g. `/api/v1`
 * @param project the one that has the files, or undefined for the Scratch project of
 *        whoever is signed in
 */
export function serverBackend(baseUrl: string, project?: OpenProject): Backend {
  const url = projectUrl(baseUrl, project)
  return {
    fs: ServerFileSystem.create(url),
    history: ServerHistory.create(url),
    serverUrl: baseUrl,
    project,
  }
}

/** @returns the address that the files of `project` are below, as `serverBackend` has it */
export function projectUrl(baseUrl: string, project?: Pick<OpenProject, 'id'>): string {
  const root = baseUrl.replace(/\/+$/, '')
  return project === undefined ? root : `${root}/projects/${encodeURIComponent(project.id)}`
}

/** Initializes the global backend to the browser's Scratch project, unless there is one. */
export async function initialize(): Promise<void> {
  current ??= localBackend(await OPFSFileSystem.create())
}

/**
 * Installs `backend` as the global file system and history, replacing any
 * existing pair. Used by non-browser hosts (e.g. the CLI) to wire in something
 * other than the browser-only OPFS default, and by the IDE as it starts, for the
 * project that it opens.
 *
 * A page has the files of one project for as long as it lives (#903). Whoever asks
 * `getFS()` for a file does so by its name alone, often after waiting for something
 * else, and would get another project's file of that name.
 */
export function setBackend(backend: Backend): void {
  current = backend
}

/**
 * @returns the global backend, assumes that it has already been successfully
 *          initialized
 */
export function getBackend(): Backend {
  if (!current) {
    throw new Error('File system not initialized')
  }
  return current
}

/** @returns the file system of the global backend */
export function getFS(): FS {
  return getBackend().fs
}

/** @returns the history that belongs to the current file system */
export function getHistory(): History {
  return getBackend().history
}
