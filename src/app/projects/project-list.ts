import type { ProjectEntry } from '../../fs/projects'

// What the list says about projects (#903). Free of the DOM, so that it tests by itself.

/**
 * @returns those of `projects` whose name has `search` in it, with Scratch first, and
 *          apart from them those that were put out of the way
 */
export function listed(
  projects: readonly ProjectEntry[],
  search: string,
): { shown: ProjectEntry[]; archived: ProjectEntry[] } {
  const wanted = search.trim().toLowerCase()
  const found = projects.filter(({ name }) => name.toLowerCase().includes(wanted))
  const others = found.filter(({ isScratch }) => !isScratch)
  return {
    shown: [
      ...found.filter(({ isScratch }) => isScratch),
      ...others.filter(({ isArchived }) => !isArchived),
    ],
    archived: others.filter(({ isArchived }) => isArchived),
  }
}
