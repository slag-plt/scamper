import { Value } from '../lang.js'
import * as Text from './text.js'

/** The most characters of a value that a message shows. */
const MAX_LENGTH = 200

/**
 * Renders a value to go inside a sentence, such as an error message: as code,
 * and cut short if it is long. It does not share the text renderer's custom
 * renderers, since those lay a value out to be shown on its own; one registered
 * here should fit in a sentence.
 */
class Renderer extends Text.Renderer {
  public override render(v: Value): string {
    return this.renderUpTo(MAX_LENGTH, v)
  }

  /** Names what the browser calls it, e.g. `[OscillatorNode]`. */
  protected override renderObject(v: object): string {
    return `[${Object.prototype.toString.call(v).slice('[object '.length, -1)}]`
  }
}

const MessageRenderer = new Renderer()
export default MessageRenderer
