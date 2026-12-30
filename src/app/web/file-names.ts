/**
 * @param kind what the name is for
 * @returns what is wrong with `name` as the name of a file or a folder, without
 *          the folder that it is in, or null if nothing is
 */
export function problemWithName(
  name: string,
  kind: 'file' | 'folder' = 'file',
): string | null {
  // It would say that the file is in a folder (#570).
  if (name.includes('/')) return `A ${kind} name cannot have a slash (/) in it.`
  if (name === '.' || name === '..') return `A ${kind} cannot be called ${name}`
  return null
}

/** @returns the part of `base` before its suffix, and the suffix with its dot, if it has one */
export function splitName(base: string): [stem: string, suffix: string] {
  const dot = base.lastIndexOf('.')
  return dot <= 0 ? [base, ''] : [base.slice(0, dot), base.slice(dot)]
}

/**
 * @returns `typed`, with `suffix` after it unless it has one of its own
 *
 * Without .scm a program does not run any more, and an image is taken for a text.
 */
export function withSuffix(typed: string, suffix: string): string {
  return typed === '' || typed.includes('.') ? typed : typed + suffix
}
