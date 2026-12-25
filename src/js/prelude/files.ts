import * as L from '../../lpm'
import { readingText } from '../program-files.js'

///// Blocking file read ///////////////////////////////////////////////////////

// N.B., suspends the current fiber, asks the scheduler to load `filename`
// asynchronously, and resumes with its contents as this call's return value
// (see SuspendSignal / Scheduler `block-on` handling). A file that cannot be
// read rejects, surfacing as a runtime error catchable by with-handler. Used by
// the Scheme `with-file` wrapper -- a JS function can no longer call the user's
// callback.
export function prelude_blockOnReadFile(filename: string): L.Value {
  throw new L.SuspendSignal(readingText(filename))
}

///// Reactive file chooser ////////////////////////////////////////////////////

export interface ReactiveFileChooser extends L.Struct {
  [L.structKind]: 'reactive-file-chooser',
  callback: L.ScamperFn,
  [L.runField]: L.RunHandle
}

export function prelude_withFileChooser(callback: L.ScamperFn): ReactiveFileChooser {
  return {
    [L.scamperTag]: 'struct',
    [L.structKind]: 'reactive-file-chooser',
    callback,
    // Captured here, where it can be: this runs during a step, whereas Vue
    // mounts the renderer afterwards, when there is no current run left to
    // resolve and the free `spawn` falls back to the foreground one. In a
    // reading there is no foreground run, so the callback was dropped (#397).
    [L.runField]: L.currentRun()
  }
}