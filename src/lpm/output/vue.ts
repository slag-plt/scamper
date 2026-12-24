import { ScamperError } from '../error'
import { Value } from '../lang'
import type { ProgramRenderers } from '../program-renderers'
import { snapshot } from '../util'
import { ErrorChannel, OutputChannel } from './channel'

export interface DisplayCallbacks {
  StartSectionCallback: (...attrs: string[]) => void
  EndSectionCallback: () => void
  /** See OutputChannel.send. */
  SendCallback: (value: Value, program?: ProgramRenderers) => void
  /** See OutputChannel.beginStatement. */
  SourceCallback: (source: string) => void
}

export interface TraceBlock {
  attrs: string[]
  value?: Value
  /** The renderers of the program that printed `value`, if it has any. */
  program?: ProgramRenderers
  /**
   * The statement that produced the blocks after this one. A block carries
   * either this or a `value`, never both: it is a caption, not output.
   */
  source?: string
}

export class VueDisplay implements OutputChannel, ErrorChannel {
  private startSection: DisplayCallbacks['StartSectionCallback']
  private endSection: DisplayCallbacks['EndSectionCallback']
  private _send: DisplayCallbacks['SendCallback']
  private _source: DisplayCallbacks['SourceCallback']
  private _totalSends = 0

  constructor({
    StartSectionCallback,
    EndSectionCallback,
    SendCallback,
    SourceCallback,
  }: DisplayCallbacks) {
    this.startSection = StartSectionCallback
    this.endSection = EndSectionCallback
    this._send = SendCallback
    this._source = SourceCallback
  }

  send(v: Value, program?: ProgramRenderers) {
    // Snapshotted because the pane draws later: see OutputChannel.send (#750).
    this._send(snapshot(v), program)
    this._totalSends++
  }

  pushLevel(...attrs: string[]) {
    this.startSection(...attrs)
  }

  popLevel() {
    this.endSection()
  }

  beginStatement(source: string) {
    // The index is for channels collecting one statement's output; the pane
    // shows every statement in order and has no use for it.
    this._source(source)
  }

  report(e: ScamperError) {
    this._send(e)
  }

  get totalSends() {
    return this._totalSends
  }
}
