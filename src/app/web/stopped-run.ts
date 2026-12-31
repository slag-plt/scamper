import { ScamperError } from '../../lpm'
import type { StopPlace } from '../../lpm/scheduler'
import { appShortcut } from './edit-commands'

/** @returns `message` with the statement that was running, if there was one */
function at(
  place: StopPlace | undefined,
  phase: 'Runtime' | 'Stopped',
  message: string,
): ScamperError {
  const said = new ScamperError(phase, message, place?.modName, place?.range)
  if (place?.source !== undefined) {
    // Its first line will do: the whole of it is in the caption above.
    const [line, ...rest] = place.source.split('\n')
    said.calls = `in ${line.trimEnd()}${rest.length > 0 ? ' …' : ''}`
  }
  return said
}

/** What the output says of a run that someone stopped. */
export const stoppedByHand = (place?: StopPlace) => at(place, 'Stopped', 'You stopped this run.')

/** What it says of one that went on until its code no longer compiled. */
export const stoppedByEdit = (place?: StopPlace) =>
  at(place, 'Stopped', 'This run stopped when the code changed.')

/** What it says of one that Autorun stopped: an error, as such a program usually has a loop that never ends. */
export const stoppedByAutorun = (place: StopPlace | undefined, seconds: number) =>
  at(place, 'Runtime',
    `This program was still running after ${seconds.toString()} seconds, so Autorun stopped it. ` +
      `Press ${appShortcut.run} to run it without a time limit.`)
