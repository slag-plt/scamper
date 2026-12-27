// The addresses that one sends to others: to share a project with them (#903), and to have
// students start from a lab (#904). Both are that of the list of projects, which has them
// sign in if need be, with the secret part of the link.

import { PROJECTS_PAGE } from './page-project'

const PROJECT = 'join'
const LAB = 'lab'

const addressFor = (parameter: string, token: string): string => {
  const url = new URL(PROJECTS_PAGE, window.location.href)
  url.searchParams.set(parameter, token)
  return url.href
}

const inAddress = (parameter: string): string | null =>
  new URLSearchParams(window.location.search).get(parameter)

/** @returns the address for the link `token` to a project */
export const shareLink = (token: string): string => addressFor(PROJECT, token)

/** @returns the address for the link `token` to a lab */
export const labLink = (token: string): string => addressFor(LAB, token)

/** @returns the link to a project that this page was opened with, if it was */
export const linkInAddress = (): string | null => inAddress(PROJECT)

/** @returns the link to a lab that this page was opened with, if it was */
export const labLinkInAddress = (): string | null => inAddress(LAB)

/** Takes the link to a project out of the address, so that a reload does not follow it again. */
export function dropLinkInAddress(): void {
  const url = new URL(window.location.href)
  url.searchParams.delete(PROJECT)
  window.history.replaceState(window.history.state, '', url)
}
