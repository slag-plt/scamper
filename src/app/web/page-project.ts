import type { Backend, Projects } from '../../fs'
import { getAccount } from '../../fs/account'
import { BROWSER_SCRATCH } from '../../fs/browser-projects'
import { readStoredConfig, type Config } from './ide-config'

/*
 * Which project a page shows (#903). It is in the address, always, so that a reload,
 * another tab and the back button stay with it.
 */

const PARAMETER = 'project'

/** @returns the id of the project in the page's address, or null if there is none */
export function projectInAddress(): string | null {
  return new URLSearchParams(window.location.search).get(PARAMETER)
}

/** @returns the page's address with the project `id` in it, or with none */
export function addressWith(id: string | null): string {
  const url = new URL(window.location.href)
  url.hash = ''
  if (id === null) url.searchParams.delete(PARAMETER)
  else url.searchParams.set(PARAMETER, id)
  return url.href
}

/** Leaves this page for one that shows the project `id`. */
export function goToProject(id: string): void {
  window.location.assign(addressWith(id))
}

let missing: string | null = null

/** @returns the project that was in the address, if it is not here and another is open */
export function missingProject(): string | null {
  return missing
}

/**
 * Opens the project in the page's address. Without one it is the project that was used
 * last in this browser, and the first time it is Scratch.
 */
export async function openPageProject(projects: Projects): Promise<Backend> {
  const asked = projectInAddress()
  const last = readStoredConfig()?.lastProject?.[getAccount() ?? '']
  const backend =
    (asked === null ? undefined : await projects.open(asked)) ??
    (last === undefined ? undefined : await projects.open(last)) ??
    (await projects.openScratch())

  const id = backend.project?.id ?? null
  // The browser's Scratch is in the bookmarks of those who were not signed in yet.
  missing = asked === BROWSER_SCRATCH || asked === id ? null : asked
  window.history.replaceState(window.history.state, '', addressWith(id))
  return backend
}

/** @returns `config` with the project `id` as the one used last by whoever is here */
export function withLastProject(config: Config, id: string): Pick<Config, 'lastProject'> {
  return { lastProject: { ...config.lastProject, [getAccount() ?? '']: id } }
}
