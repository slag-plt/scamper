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
