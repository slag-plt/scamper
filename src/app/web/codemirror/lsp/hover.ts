import type { MarkupContent } from 'vscode-languageserver-protocol'
import { identifierAt } from '../../../../scheme/token'
import {
  functionDocMarkdown,
  lookupFunctionDoc,
  lookupModuleDoc,
  moduleDocMarkdown,
} from './docs'

/** Hover content plus the half-open `[from, to)` span of the identifier it describes. */
export interface HoverResult {
  contents: MarkupContent
  from: number
  to: number
}

/**
 * Builds hover documentation for the identifier at [offset], if any.
 * @param folder the folder that the program is in
 * @param isLinted whether a name that is not defined is reported anyway, with how to get it
 * @returns the rendered docs and the identifier's span, or null when the
 *          offset isn't on a documented identifier
 */
export async function hoverAt(
  src: string,
  offset: number,
  folder = '',
  isLinted = false,
): Promise<HoverResult | null> {
  const ident = identifierAt(src, offset)
  if (ident === undefined) {
    return null
  }
  // Modules first: inside an import the name is a module, and asking about
  // functions there would answer about a function that merely shares its name
  // (#411). Everywhere else this finds nothing and costs one parse.
  const module = lookupModuleDoc(src, ident.name, ident.from)
  if (module !== undefined) {
    return {
      contents: moduleDocMarkdown(module.module, module.doc),
      from: ident.from,
      to: ident.to,
    }
  }
  const found = await lookupFunctionDoc(src, ident.name, ident.from, folder)
  if (found === undefined) {
    return null
  }
  return {
    contents: functionDocMarkdown(isLinted ? { ...found, note: undefined } : found),
    from: ident.from,
    to: ident.to,
  }
}
