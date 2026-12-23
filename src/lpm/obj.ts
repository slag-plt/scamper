import { ScamperError } from './error.js'
import type { Value } from './lang.js'
import MessageRenderer from './renderers/message.js'
import { setKey } from './util.js'

/**
 * Builds a map from alternating keys and values -- what a `{k1 v1 ...}`
 * literal and `make-hash` both do, defined once here so the literal and the
 * procedure cannot drift (#751), as the text renderer is for the printed
 * form.
 *
 * Raises rather than reporting a blame name: a caller reached through an
 * application already gets `(make-hash) ` from the call site, and naming
 * itself here would say it twice (#685).
 *
 * @param args alternating keys and values; each key must be a string
 */
export function objFromArgs(args: Value[]): Record<string, Value> {
  if (args.length % 2 !== 0) {
    throw new ScamperError(
      'Runtime',
      `A map requires an even number of arguments (alternating keys and values), received ${args.length.toString()}`,
    )
  }
  const ret: Record<string, Value> = {}
  for (let i = 0; i < args.length; i += 2) {
    const key = args[i]
    if (typeof key !== 'string') {
      throw new ScamperError(
        'Runtime',
        `A map key must be a string, received ${MessageRenderer.render(key)}`,
      )
    }
    setKey(ret, key, args[i + 1])
  }
  return ret
}
