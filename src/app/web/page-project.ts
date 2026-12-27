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

const SHARE = '#share='
const OPEN = '#open='

/** @returns that address, for a page that opens `file` and asks how to share the project */
export function addressToShare(id: string, file: string): string {
  return addressWith(id) + SHARE + encodeURIComponent(file)
}

/** @returns the file to open for that, if this page is such a one. Only once. */
export const takeFileToShare = () => takeFile(SHARE)

/** @returns the file to open, if a link to this page has one. Only once. */
export const takeFileToOpen = () => takeFile(OPEN)

function takeFile(what: string): string | null {
  const { hash } = window.location
  if (!hash.startsWith(what)) return null
  window.history.replaceState(window.history.state, '', addressWith(projectInAddress()))
  try {
    return decodeURIComponent(hash.slice(what.length))
  } catch {
    // Someone has changed it.
    return null
  }
}

/** Leaves this page for one that shows the project `id`. */
export function goToProject(id: string): void {
  leaveFor(addressWith(id))
}

/**
 * Leaves this page.
 * @param how 'replace' if the back button should not lead here again
 */
export function leaveFor(address: string, how: 'assign' | 'replace' = 'assign'): void {
  window.location[how](address)
}

/** The page that lists the projects (`src/app/projects/`), next to this one. */
export const PROJECTS_PAGE = 'projects.html'

/** The id of the section of that page with the account of whoever is signed in (#920). */
export const ACCOUNT_SECTION = 'account'

/** The address of that section. */
export const YOUR_ACCOUNT = `${PROJECTS_PAGE}#${ACCOUNT_SECTION}`

/** @returns whether that page was opened for it */
export const isForAccount = () => window.location.hash === `#${ACCOUNT_SECTION}`

/** Has the page open for the projects from now on. */
export function forgetAccount(): void {
  const { pathname, search } = window.location
  if (isForAccount()) window.history.replaceState(window.history.state, '', pathname + search)
}

/** The page on which instructors run labs (`src/app/labs/`, #904). */
export const LABS_PAGE = 'labs.html'

const LAB_PARAMETER = 'lab'

/** @returns the address of that page for the lab `id` */
export function labsPageWith(id: string): string {
  return `${LABS_PAGE}?${new URLSearchParams({ [LAB_PARAMETER]: id }).toString()}`
}

/** @returns the lab that that page was opened for, or null for the list of them */
export function labInAddress(): string | null {
  return new URLSearchParams(window.location.search).get(LAB_PARAMETER)
}

/** The pages of administrators (#920), the first of which `/admin` opens with. */
export const ADMIN_PAGES = ['overview', 'accounts', 'log', 'database'] as const

export type AdminPage = (typeof ADMIN_PAGES)[number]

const PAGE_PARAMETER = 'page'
const ACCOUNT_PARAMETER = 'account'

const adminAddress = (parameters: string[][]) =>
  // Which is /admin on a server, and admin.html where there is none.
  `${window.location.pathname}?${new URLSearchParams(parameters).toString()}`

/** @returns the address of one of those, with what else it says there */
export const adminPage = (page: AdminPage, others: Record<string, string> = {}): string =>
  adminAddress([[PAGE_PARAMETER, page], ...Object.entries(others)])

/**
 * @param id an account, or null for the list of them
 * @param project one of its projects, or null for the account itself
 * @returns the address of the page for that
 */
export function adminPageWith(id: string | null, project: string | null = null): string {
  if (id === null) return adminPage('accounts')
  const account = [ACCOUNT_PARAMETER, id]
  return adminAddress(project === null ? [account] : [account, [PARAMETER, project]])
}

/** @returns which of them is open. That of one account is among the accounts. */
export function adminPageInAddress(): AdminPage {
  const parameters = new URLSearchParams(window.location.search)
  if (parameters.has(ACCOUNT_PARAMETER)) return 'accounts'
  return ADMIN_PAGES.find((page) => page === parameters.get(PAGE_PARAMETER)) ?? ADMIN_PAGES[0]
}

/** @returns the account that that page was opened for, or null for the list of them */
export function accountInAddress(): string | null {
  const id = new URLSearchParams(window.location.search).get(ACCOUNT_PARAMETER)
  return id === '' ? null : id
}

/**
 * @param file one to open there, if any
 * @returns the address of the IDE for the project `id`, as those pages link to it
 */
export function ideWith(id: string, file: string | null = null): string {
  const address = `index.html?${new URLSearchParams({ [PARAMETER]: id }).toString()}`
  return file === null ? address : address + OPEN + encodeURIComponent(file)
}

const MISSING_PARAMETER = 'missing'

/** @returns the address of that page, where it says that there is no project `missing` */
export function projectsPageWithout(missing: string | null): string {
  // The browser's Scratch is not one that somebody can miss.
  if (missing === null || missing === BROWSER_SCRATCH) return PROJECTS_PAGE
  return `${PROJECTS_PAGE}?${new URLSearchParams({ [MISSING_PARAMETER]: missing }).toString()}`
}

/** @returns the project that is not here, if someone came to that page for this */
export function missingProject(): string | null {
  return new URLSearchParams(window.location.search).get(MISSING_PARAMETER)
}

/**
 * Opens the project in the page's address. Without one it is the project that was used
 * last in this browser, and the first time it is Scratch.
 * @returns 'missing' if the one in the address is not among `projects`
 */
export async function openPageProject(projects: Projects): Promise<Backend | 'missing'> {
  const asked = projectInAddress()
  const found = asked === null ? undefined : await projects.open(asked)
  // The browser's Scratch is in the bookmarks of those who were not signed in yet.
  if (asked !== null && asked !== BROWSER_SCRATCH && found === undefined) return 'missing'

  const backend = found ?? (await openLast(projects)) ?? (await projects.openScratch())
  const { hash } = window.location
  window.history.replaceState(
    window.history.state, '', addressWith(backend.project?.id ?? null) + hash)
  return backend
}

/** @returns the project that was used last in this browser, if it still is one's own */
async function openLast(projects: Projects): Promise<Backend | undefined> {
  const id = readStoredConfig()?.lastProject?.[getAccount() ?? '']
  const last = id === undefined ? undefined : await projects.open(id)
  // Someone who ran no lab then may do now. A student's project only opens by its address,
  // since the student sees who is there.
  return last?.project?.role === 'instructor' ? undefined : last
}

/** @returns `config` with the project `id` as the one used last by whoever is here */
export function withLastProject(config: Config, id: string): Pick<Config, 'lastProject'> {
  return { lastProject: { ...config.lastProject, [getAccount() ?? '']: id } }
}
