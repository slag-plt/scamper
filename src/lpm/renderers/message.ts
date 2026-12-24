import { Value } from '../lang.js'
import { mkDraw } from './loops.js'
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

  /** Renders `v` for somewhere with a different amount of room. */
  public renderUpTo(maxLength: number, v: Value): string {
    // Every value writes at least one character, so no more than this many can
    // show. Stopping there keeps a long list cheap.
    let left = maxLength
    const write = (x: Value): string => (left-- <= 0 ? '' : draw(x))
    const draw = mkDraw(
      () => undefined,
      (x) =>
        this.getCustomRendererFor(x)?.(x, write, {}) ?? this.renderCode(x, write),
      (words) => words,
    )
    const text = write(v)
    return text.length > maxLength ? `${text.slice(0, maxLength)}…` : text
  }

  /** Names what the browser calls it, e.g. `[OscillatorNode]`. */
  protected override renderObject(v: object): string {
    return `[${Object.prototype.toString.call(v).slice('[object '.length, -1)}]`
  }
}

const MessageRenderer = new Renderer()
export default MessageRenderer
