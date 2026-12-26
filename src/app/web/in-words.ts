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
