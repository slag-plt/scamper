import { Value } from './lang.js'
import { Renderer } from './renderers/text.js'

// Its own renderer, with none of the custom ones, so it shows what a value is
// made of.
const debugRenderer = new Renderer()

/**
 * @returns `v` as text, for debugging only. A value a user will see goes
 * through a renderer: `MessageRenderer` inside a sentence, `TextRenderer` when
 * it is shown on its own.
 */
export function toString(v: Value): string {
  return debugRenderer.render(v)
}
