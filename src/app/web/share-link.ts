// The address that one sends to someone to share a project with them (#903): that of the
// list of projects, which has them sign in if need be, with the secret part of the link.

import { PROJECTS_PAGE } from './page-project'

const PARAMETER = 'join'

/** @returns the address for the link `token` */
export function shareLink(token: string): string {
  const url = new URL(PROJECTS_PAGE, window.location.href)
  url.searchParams.set(PARAMETER, token)
  return url.href
}

/** @returns the link in the address that this page was opened with, if there is one */
export function linkInAddress(): string | null {
  return new URLSearchParams(window.location.search).get(PARAMETER)
}

/** Takes the link out of the address, so that a reload does not follow it again. */
export function dropLinkInAddress(): void {
  const url = new URL(window.location.href)
  url.searchParams.delete(PARAMETER)
  window.history.replaceState(window.history.state, '', url)
}
