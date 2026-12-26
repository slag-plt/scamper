import type { ProjectEntry } from '../../fs/projects'

const and = new Intl.ListFormat('en', { type: 'conjunction' })

/** How many are named before the rest are only counted. */
const MAX_NAMED = 3

/** @returns `names` as in "Ben, Cleo, and Dan", or "Ben, Cleo, Dan, and 4 others" */
export function inWords(names: readonly string[]): string {
  const more = names.length - MAX_NAMED
  // One more takes no more room than saying that there is one more.
  return and.format(more <= 1
    ? names
    : [...names.slice(0, MAX_NAMED), `${more.toString()} others`])
}

/** @returns who has `project`, as in "with Ben", or "from Cleo, with Ben, view only" */
export function whoHas(
  { role, owner, others }: Pick<ProjectEntry, 'role' | 'owner' | 'others'>,
): string {
  // The others begin with the owner, unless that is who asks.
  const rest = role === 'owner' ? others : others.slice(1)
  const parts = [
    ...(role === 'owner' ? [] : [`from ${owner}`]),
    ...(rest.length === 0 ? [] : [`with ${inWords(rest)}`]),
    ...(role === 'view' ? ['view only'] : []),
  ]
  return parts.length === 0 ? 'only you' : parts.join(', ')
}
