import { ScamperError } from './error.js'
import type { Value } from './lang.js'
import type { Range } from './range.js'
import MessageRenderer from './renderers/message.js'

/**
 * Carries the value a program reports back to its caller. Apart from the other
 * errors so that `error.ts`, which the renderers are built on, needs none of
 * them.
 */
export class ReportError extends ScamperError {
  constructor(
    public value: Value,
    public range: Range,
  ) {
    super('Runtime', `Reported value: ${MessageRenderer.render(value)}`)
  }
}
