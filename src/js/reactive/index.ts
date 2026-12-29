import * as L from '../../lpm'
import MessageRenderer from '../../lpm/renderers/message.js'
import { NoteHandlers, NoteMsg } from '../music/index.js'
import { requireBrowser } from '../browser.js'
import { isForPrograms } from '../keys.js'
import { toElement } from '../html/element.js'
import { sceneToCanvas, showScene } from '../scene/paint.js'
import { emptyScene, isScene } from '../scene/scene.js'

/***** Reactive Components ****************************************************/

/**
 * A ReactiveElement is an element that reacts to messages.
 */
export interface ReactiveElement {
  draw (): void
  update (msg: Msg): void
  getElement (): HTMLElement
}

/**
 * A Subscription is a function that registers an event of interest with
 * a ReactiveElement.
 */
interface Subscription extends L.Struct {
  [L.scamperTag]: 'struct',
  [L.structKind]: 'subscription',
  register: (react: ReactiveElement) => void
}

export function reactive_subscriptionQ(v: L.Value): boolean {
  return L.isStructKind(v, 'subscription')
}

/**
 * A ReactiveScene is a canvas that shows a scene, as a view over a model of
 * type T.
 */
class ReactiveScene<T> implements ReactiveElement {
  // The run this component belongs to, captured at construction -- which
  // happens while the program is stepping. Its draw loop and its updates fire
  // long afterwards, when a lookup would find the foreground program instead
  // (#375).
  private readonly run: L.RunHandle = L.currentRun()

  // Empty until the first scene arrives, which has the size.
  private readonly canvas = sceneToCanvas(emptyScene)
  state: T
  /* (state: T) => Scene */
  viewFunc: L.ScamperFn
  /* (msg: Msg, state: T) => T */
  updateFunc: L.ScamperFn
  isDirty: boolean
  finished: boolean
  // Update and view can no longer be called synchronously from JS -- each runs
  // as a fiber (L.spawn). Messages are queued and applied one at a time (so the
  // model is never mutated by two overlapping update fibers), with a waiting
  // tick or hover position coalesced rather than queued (see enqueue, #725),
  // and the view is coalesced on the rAF loop: at most one view fiber in
  // flight, run only when the model is dirty. So a view that takes longer than
  // a frame costs frame *rate* and nothing else -- no second view starts behind
  // it, and the canvas keeps the last scene until this one is finished.
  private queue: Msg[] = []
  private updating = false
  private drawing = false

  constructor(state: T, view: L.ScamperFn, update: L.ScamperFn) {
    this.state = state
    this.viewFunc = view
    this.updateFunc = update
    this.isDirty = true
    this.finished = false
    // Stop the draw loop (and short-circuit updates) when the program is
    // re-run/stopped, so this component doesn't leak into the next run.
    this.run.signal?.addEventListener('abort', () => {
      this.finished = true
    })

    const doFrame = (_time: number) => {
      this.draw()
      if (!this.finished) {
        requestAnimationFrame(doFrame)
      }
    }

    requestAnimationFrame(doFrame)
  }

  getState() { return this.state }

  draw () {
    if (this.finished || this.drawing || !this.isDirty) {
      return
    }
    this.drawing = true
    this.isDirty = false
    this.run.spawn(this.viewFunc, [this.state as L.Value], (scene, viewFailed) => {
      if (viewFailed) {
        this.endFrame(true)
        return
      }
      // In a fiber as well, so that an error in it is reported like any other.
      // The function has no name, or the error would show a call to it.
      this.run.spawn((s: L.Value) => { this.paint(s) }, [scene], (_, failed) => {
        this.endFrame(failed)
      })
    })
  }

  /** After an error, which has been reported, the last scene stays up. */
  private endFrame(failed: boolean): void {
    this.drawing = false
    this.finished ||= failed
  }

  /**
   * Shows what the view returned, all in this one call, so that the browser
   * never puts part of a frame on screen (#724).
   */
  private paint(scene: L.Value): void {
    // Stopped mid-frame: a spawned fiber is not a child of its run, so a cancel
    // does not reach this one and it finishes anyway. `aborted` rather than
    // `finished`, which an *update* error also sets: that frame is still shown.
    if (this.run.signal?.aborted === true) {
      return
    }
    if (!isScene(scene)) {
      throw new L.ScamperError(
        'Runtime',
        `expected view to return a scene, received ${MessageRenderer.render(scene)}`,
        undefined,
        undefined,
        'reactive-scene',
      )
    }
    showScene(this.canvas, scene)
  }

  update (msg: Msg) {
    if (this.finished) {
      return
    }
    this.queue = enqueue(this.queue, msg)
    this.processQueue()
  }

  private processQueue() {
    if (this.updating || this.finished || this.queue.length === 0) {
      return
    }
    this.updating = true
    const msg = L.shiftRequired(this.queue, 'the message queue')
    this.run.spawn(this.updateFunc, [msg, this.state as L.Value], (newState, failed) => {
      if (failed) {
        this.finished = true // the error was reported to the output pane
      } else {
        this.state = newState as T
        this.isDirty = true
      }
      this.updating = false
      this.processQueue()
    })
  }

  getElement (): HTMLCanvasElement { return this.canvas }
}

/**
 * Does nothing where there is no page to show the scene on. An error would stop
 * a file that a Gradescope harness imports to grade its view and update.
 */
export function reactive_reactiveScene (
    init: L.Value,
    view: L.ScamperFn,
    update: L.ScamperFn,
    ...subscriptions: Subscription[]): HTMLCanvasElement | undefined {
  if (typeof document === 'undefined') { return undefined }
  const react = new ReactiveScene(init, view, update)
  subscriptions.forEach(sub => { sub.register(react) })
  return react.getElement()
}

/**
 * A ReactiveContainer is an HTML subtree that acts as a view over a model of
 * type T.
 */
class ReactiveContainer<T> implements ReactiveElement {
  // The run this component belongs to, captured at construction -- which
  // happens while the program is stepping. Its draw loop and its updates fire
  // long afterwards, when a lookup would find the foreground program instead
  // (#375).
  private readonly run: L.RunHandle = L.currentRun()

  container: HTMLDivElement
  state: T
  /* (state: T) => HTMLElement | Drawing | Scene */
  viewFunc: L.ScamperFn
  /* (msg: Msg, state: T) => T */
  updateFunc: L.ScamperFn
  finished: boolean
  // As with ReactiveScene, update and view run as fibers (L.spawn). Messages
  // are processed one at a time, each fully (update, then re-render) before the
  // next, so a message never sees a half-applied update -- and a waiting tick
  // or hover position is coalesced rather than queued (see enqueue, #725).
  // This component is the more exposed of the two: it re-renders per message
  // rather than once a frame, so its per-message bill is the larger.
  private queue: Msg[] = []
  private processing = false

  constructor(state: T, view: L.ScamperFn, update: L.ScamperFn) {
    this.container = document.createElement('div')
    this.state = state
    this.viewFunc = view
    this.updateFunc = update
    this.finished = false
    // Stop processing messages when the program is re-run/stopped, so this
    // component doesn't leak into the next run.
    this.run.signal?.addEventListener('abort', () => {
      this.finished = true
    })
  }

  // Renders the current state: run the view fiber, then swap its result into the
  // container. N.B., a virtual-DOM diff would be more efficient than the full
  // re-render here.
  private renderView(onDone?: () => void) {
    this.run.spawn(this.viewFunc, [this.state as L.Value], (result, viewFailed) => {
      if (viewFailed) {
        onDone?.()
        return
      }
      // In a fiber as well, as in ReactiveScene: painting a scene can fail.
      this.run.spawn((v: L.Value) => { this.show(v) }, [result], () => onDone?.())
    })
  }

  /** Shows what the view returned. Anything that cannot be shown changes nothing. */
  private show(result: L.Value): void {
    const element = toElement(result)
    if (element !== undefined) {
      this.container.replaceChildren(element)
    }
  }

  draw () {
    this.renderView()
  }

  update (msg: Msg) {
    if (this.finished) {
      return
    }
    this.queue = enqueue(this.queue, msg)
    this.processQueue()
  }

  private processQueue() {
    if (this.processing || this.finished || this.queue.length === 0) {
      return
    }
    this.processing = true
    const msg = L.shiftRequired(this.queue, 'the message queue')
    this.run.spawn(this.updateFunc, [msg, this.state as L.Value], (newState, failed) => {
      if (failed) {
        this.finished = true // the error was reported to the output pane
        this.processing = false
        return
      }
      this.state = newState as T
      this.renderView(() => {
        this.processing = false
        this.processQueue()
      })
    })
  }

  getElement (): HTMLElement { return this.container }
}

export function reactive_reactiveContainer(
    init: L.Value,
    view: L.ScamperFn,
    update: L.ScamperFn,
    ...subscriptions: Subscription[]): HTMLDivElement {
  requireBrowser()
  const react = new ReactiveContainer(init, view, update)
  subscriptions.forEach(sub => { sub.register(react) })
  react.draw()
  return react.getElement() as HTMLDivElement
}

/***** Messages and Events ****************************************************/

type Msg =
    ButtonClickMsg
  | MouseClickMsg
  | MouseHoverMsg
  | KeyDownMsg
  | KeyUpMsg
  | TimerMsg
  | NoteMsg   // from music

/**
 * The newer of two messages of the same *sampled* kind, or undefined when a
 * newer message cannot stand in for `old`.
 *
 * A sampled message -- a timer tick, a hover position, a key's auto-repeat --
 * reports a signal that is still going on, so only the latest one is
 * interesting. Every other kind, the initial press of a key included, is
 * something the student did, and each one means something on its own.
 */
function merged(old: Msg, msg: Msg): Msg | undefined {
  // A switch, rather than a table keyed by kind: this is what narrows the union.
  switch (msg[L.structKind]) {
    case 'event-timer':
      return old[L.structKind] === 'event-timer'
        // The time that passed is summed rather than discarded, so a model
        // that integrates `elapsed` keeps real-time pace however far behind it
        // falls. A model that counts ticks instead advances more slowly, which
        // is what a dropped frame honestly means.
        ? { ...msg, elapsed: old.elapsed + msg.elapsed }
        : undefined
    case 'event-mouse-hover':
      return old[L.structKind] === 'event-mouse-hover' ? msg : undefined
    case 'event-key-down':
      // Auto-repeat is a machine-rate source too -- around 30 a second for as
      // long as the key is held -- so "hold an arrow to move" floods the queue
      // exactly as a timer does, and the lag outlives the release. Only a
      // repeat merges, and only into a repeat of the same key: the initial
      // press is something the student did and is always delivered, and a
      // second key held at once is never swallowed by the first.
      return old[L.structKind] === 'event-key-down' &&
        old.key === msg.key &&
        old[repeatField] &&
        msg[repeatField]
        ? msg
        : undefined
    default:
      return undefined
  }
}

/**
 * `queue` with `msg` added, folded into a waiting message of the same sampled
 * kind rather than growing the queue (#725).
 *
 * Each message costs a whole fiber to process, so without this a component
 * whose update cannot keep up queues them forever: memory, and -- what a
 * student actually notices -- a click waiting behind every stale tick. The
 * survivor goes to the back, which is where it belongs: being the newest, it
 * happened after everything already waiting.
 *
 * A timer never merges while a program keeps up: `setInterval` cannot have two
 * callbacks pending at once, so two waiting ticks mean the update has survived
 * two scheduler yields. Hover is not quite so safe -- several `mousemove` tasks
 * can queue, and an input task outranks the scheduler's own continuation -- so
 * two positions can land in one gap even when nothing is behind. Browsers
 * coalesce pointer moves to roughly one a frame, so this is rare, and the
 * alternative is the latency this fixes.
 */
function enqueue(queue: Msg[], msg: Msg): Msg[] {
  for (let i = 0; i < queue.length; i++) {
    const combined = merged(queue[i], msg)
    if (combined !== undefined) {
      return [...queue.slice(0, i), ...queue.slice(i + 1), combined]
    }
  }
  return [...queue, msg]
}

interface ButtonClickMsg extends L.Struct {
  [L.structKind]: 'event-button-click',
  id: string
}

interface MouseClickMsg extends L.Struct {
  [L.structKind]: 'event-mouse-click',
  button: number, x: number, y: number
}

interface MouseHoverMsg extends L.Struct {
  [L.structKind]: 'event-mouse-hover',
  x: number, y: number
}

interface TimerMsg extends L.Struct {
  [L.structKind]: 'event-timer',
  time: number, elapsed: number
}

/**
 * The field a key-down message carries its auto-repeat flag in. Hidden --
 * `##...##` -- so `getFieldsOfStruct` filters it out and pattern matching,
 * equality and every renderer stay blind to it: `(event-key-down key)` is still
 * a one-field struct to a student.
 */
const repeatField = '##repeat##'

interface KeyDownMsg extends L.Struct {
  [L.structKind]: 'event-key-down',
  key: string,
  [repeatField]: boolean
}

interface KeyUpMsg extends L.Struct {
  [L.structKind]: 'event-key-up',
  key: string
}

function subscription(sub: (react: ReactiveElement) => void): Subscription {
  return { [L.scamperTag]: 'struct', [L.structKind]: 'subscription', register: sub }
}

// N.B., every subscription registers its listener/timer with the current run's
// AbortSignal so it is torn down when the program is re-run/stopped (see
// currentRunSignal); otherwise a previous run's events would keep updating.

export function reactive_onButtonClick(button: HTMLButtonElement): Subscription {
  // Captured here rather than inside the callback below, which may run
  // after the step that registered it (#375).
  const run = L.currentRun()
  return subscription((react) => {
    button.addEventListener('click', () => {
      react.update({
        [L.scamperTag]: 'struct', [L.structKind]: 'event-button-click',
        id: button.id
      })
    }, { signal: run.signal })
  })
}

export function reactive_onMouseClick(): Subscription {
  // Captured here rather than inside the callback below, which may run
  // after the step that registered it (#375).
  const run = L.currentRun()
  return subscription((react) => {
    react.getElement().addEventListener('click', (event) => {
      const rect = react.getElement().getBoundingClientRect()
      react.update({
        [L.scamperTag]: 'struct', [L.structKind]: 'event-mouse-click',
        button: event.button, x: event.clientX - rect.left, y: event.clientY - rect.top
      })
    }, { signal: run.signal })
  })
}

export function reactive_onMouseHover(): Subscription {
  // Captured here rather than inside the callback below, which may run
  // after the step that registered it (#375).
  const run = L.currentRun()
  return subscription((react) => {
    react.getElement().addEventListener('mousemove', (event) => {
      const rect = react.getElement().getBoundingClientRect()
      react.update({
        [L.scamperTag]: 'struct', [L.structKind]: 'event-mouse-hover',
        x: event.clientX - rect.left, y: event.clientY - rect.top
      })
    }, { signal: run.signal })
  })
}

export function reactive_onKeyDown(): Subscription {
  // Captured here rather than inside the callback below, which may run
  // after the step that registered it (#375).
  const run = L.currentRun()
  return subscription((react) => {
    document.addEventListener('keydown', (event) => {
      if (!isForPrograms(event)) return
      react.update({
        [L.scamperTag]: 'struct', [L.structKind]: 'event-key-down',
        key: event.key,
        [repeatField]: event.repeat
      })
    }, { signal: run.signal })
  })
}

export function reactive_onKeyUp(): Subscription {
  // Captured here rather than inside the callback below, which may run
  // after the step that registered it (#375).
  const run = L.currentRun()
  return subscription((react) => {
    document.addEventListener('keyup', (event) => {
      if (!isForPrograms(event)) return
      react.update({
        [L.scamperTag]: 'struct', [L.structKind]: 'event-key-up',
        key: event.key
      })
    }, { signal: run.signal })
  })
}

export function reactive_onTimer(interval: number): Subscription {
  // Captured here rather than inside the callback below, which may run
  // after the step that registered it (#375).
  const run = L.currentRun()
  return subscription((react) => {
    let time = performance.now()
    const signal = run.signal
    const id = setInterval(() => {
      const now = performance.now()
      react.update({
        [L.scamperTag]: 'struct', [L.structKind]: 'event-timer',
        time: now, elapsed: now - time
      })
      time = now
    }, interval)
    signal?.addEventListener('abort', () => { clearInterval(id) })
  })
}

export function reactive_onNote(handlers: NoteHandlers): Subscription {
  // No run captured: this registers no listener and no timer, so there is
  // nothing to tear down and nothing to spawn.
  return subscription((react) => {
    handlers.push((msg) => { react.update(msg) })
  })
}

/***** Exports ****************************************************************/

// Reactive components

// Subscriptions
