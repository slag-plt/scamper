import { Value } from '../lang.js'
import { OutputChannel, ErrorChannel } from '../../lpm/output'
import { ScamperError } from '../error.js'
import type { RenderOptions } from '../renderers'
import TextRenderer from '../renderers/text'

export class ConsoleOutput implements OutputChannel, ErrorChannel {
  seenError = false
  private _totalSends = 0

  constructor(private readonly options: RenderOptions = {}) {}

  send(v: Value): void {
    console.log(TextRenderer.render(v, this.options))
    this._totalSends++
  }

  report(e: ScamperError): void {
    this.seenError = true
    console.error(TextRenderer.render(e))
    if (e.calls !== undefined) console.error(`  ${e.calls}`)
  }

  pushLevel(..._attrs: string[]) {
    /* nothing to do! */
  }

  popLevel() {
    /* nothing to do! */
  }

  get totalSends() {
    return this._totalSends
  }
}
