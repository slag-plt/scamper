import { builtinLibs, libraryIncludes } from './builtin-registry.js'

/**
 * @returns what a program that does not have `name` has to change to use it, as a
 *   sentence, or undefined if it is not in anything that can be imported
 * @param qualified the names, such as `img.circle`, that the program has it under
 */
export function howToGet(name: string, qualified: readonly string[]): string | undefined {
  if (qualified.length > 0) return `Write ${qualified.join(' or ')} to use it.`
  const libraries = [...builtinLibs]
    .filter(([, { bindings }]) => bindings.has(name))
    .map(([library]) => library)
  // Where one library includes another, the larger one alone will do.
  const imports = libraries
    .filter((library) => !libraries.some((l) => libraryIncludes.get(l)?.includes(library)))
    .map((library) => `(import ${library})`)
  return imports.length > 0 ? `Add ${imports.join(' or ')} to use it.` : undefined
}

/**
 * What to say of a name that nothing defines, both before a program runs and once it
 * needs the name, so that they read as one problem.
 * @param qualified as for {@link howToGet}
 */
export function notDefinedMsg(name: string, qualified: readonly string[] = []): string {
  const hint = howToGet(name, qualified)
  return `${name} is not defined.${hint === undefined ? '' : ` ${hint}`}`
}
