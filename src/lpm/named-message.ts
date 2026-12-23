/**
 * An error's message, led by the procedure that raised it (#685): `car:
 * expected ...`. Left as it is when it already names something, or when the
 * student raised it through `error`, which says nothing about the problem.
 *
 * Takes the parts rather than a ScamperError, and imports nothing, so that the
 * components that draw a value can use it without an import cycle.
 */
export function namedMessage(e: { message: string; source?: unknown }): string {
  const isNamed =
    typeof e.source !== 'string' || e.source === 'error' || /^\S+: /.test(e.message)
  return isNamed ? e.message : `${e.source as string}: ${e.message}`
}
