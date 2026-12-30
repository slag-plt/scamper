import { ref } from 'vue'
import * as SingleInstance from '../single-instance'

/*
 * Only one tab at a time works with the files in this browser (see single-instance.ts).
 * Whoever opens another can go on in that one: it asks the tab that has the files to save
 * and close them, and then takes the lock from it. It also takes it if no answer comes,
 * since a browser may have frozen that tab, which saved as it went out of sight.
 */

/** What tabs say to each other. */
type Message =
  | { type: 'ask' }
  /** The other tab is there, and at it. */
  | { type: 'saving' }
  /** @property unsaved the file that it could not save, and so keeps with all others */
  | { type: 'done'; unsaved: string | null }

const CHANNEL = 'scamper-one-tab'

/** How long the other tab may take to say that it is there. */
export const ANSWER_MS = 3000
/** How long it may then take to save. */
export const SAVING_MS = 10_000

/** Set as this tab loads again, to use Scamper here right away. */
const USE_HERE = 'scamper-use-here'

/**
 * Why Scamper cannot be used in this tab:
 * - `other`: another one had it first.
 * - `saved`: another one took over, after everything here was saved.
 * - `taken`: another one took over without that.
 */
export type Elsewhere = 'other' | 'saved' | 'taken'

export interface OneTabHooks {
  /**
   * Saves and closes everything for another tab.
   * @returns the file that cannot be saved, if there is one. Then all stays open.
   */
  handOver: () => Promise<string | null>
  /** Closes everything without saving, as the files are another tab's by now. */
  letGo: () => void
  /** Loads this page again. */
  reload: () => void
}

/**
 * Asks the tab that has the files for them.
 * @returns the file that it could not save, or null if they can be taken
 */
function askOtherTab(): Promise<string | null> {
  const channel = new BroadcastChannel(CHANNEL)
  return new Promise<string | null>((resolve) => {
    let timer = setTimeout(resolve, ANSWER_MS, null)
    channel.onmessage = ({ data }: MessageEvent<Message>) => {
      if (data.type === 'ask') return
      clearTimeout(timer)
      if (data.type === 'done') resolve(data.unsaved)
      else timer = setTimeout(resolve, SAVING_MS, null)
    }
    channel.postMessage({ type: 'ask' } satisfies Message)
  }).finally(() => { channel.close() })
}

/** Keeps to one tab at a time, for a page that works with the files in this browser. */
export function useOneTab(hooks: OneTabHooks) {
  /** Why Scamper cannot be used here now, or null if it can. */
  const elsewhere = ref<Elsewhere | null>(null)
  /** The file that the other tab could not save when it was last asked. */
  const unsaved = ref<string | null>(null)
  const isAsking = ref(false)

  let channel: BroadcastChannel | null = null
  let waiting: AbortController | null = null
  let onHeld: (() => void) | null = null

  // ---------- with the files ----------

  /** Answers other tabs, now that this one has the files. */
  function listen() {
    channel?.close()
    const own = new BroadcastChannel(CHANNEL)
    channel = own
    const say = (message: Message) => {
      // It is closed if another tab did not wait for this.
      if (channel === own) own.postMessage(message)
    }
    let isAnswering = false
    own.onmessage = async ({ data }: MessageEvent<Message>) => {
      if (data.type !== 'ask' || isAnswering) return
      isAnswering = true
      say({ type: 'saving' })
      const file = await hooks.handOver()
      if (file === null && channel === own) elsewhere.value = 'saved'
      say({ type: 'done', unsaved: file })
      isAnswering = false
    }
  }

  function stopListening() {
    channel?.close()
    channel = null
  }

  /** To be called when another tab has the files, and this one had them before. */
  function lose() {
    stopListening()
    if (elsewhere.value === null) {
      hooks.letGo()
      elsewhere.value = 'taken'
    }
    wait()
  }

  // ---------- without them ----------

  /** Goes on by itself once no other tab has the files. */
  function wait() {
    waiting = new AbortController()
    void SingleInstance.waitForLock(waiting.signal, lose).then((isHeld) => { if (isHeld) goOn() })
  }

  function goOn() {
    if (elsewhere.value === null) return
    if (elsewhere.value !== 'other') {
      // What this page knows of the files is out of date.
      hooks.reload()
      return
    }
    elsewhere.value = null
    listen()
    onHeld?.()
  }

  /** @returns whether this tab has the files now. If not, the other one cannot save. */
  async function takeOver(): Promise<boolean> {
    if (await SingleInstance.acquireLock(lose)) return true
    unsaved.value = await askOtherTab()
    if (unsaved.value !== null) return false
    await SingleInstance.takeLock(lose)
    return true
  }

  /** @returns whether this tab has the files, which it gets if no other one does */
  async function isFree(): Promise<boolean> {
    if (!(await SingleInstance.acquireLock(lose))) return false
    listen()
    return true
  }

  /** Waits until this tab has the files, and asks whoever sits there meanwhile. */
  async function claim(): Promise<void> {
    const isWanted = sessionStorage.getItem(USE_HERE) !== null
    sessionStorage.removeItem(USE_HERE)
    if (isWanted && (await takeOver())) {
      listen()
      return
    }
    if (await isFree()) return
    elsewhere.value = 'other'
    const held = new Promise<void>((resolve) => { onHeld = resolve })
    wait()
    return held
  }

  /** Goes on in this tab rather than in the other one. */
  async function useHere(): Promise<void> {
    if (isAsking.value) return
    if (elsewhere.value !== 'other') {
      // The other tab keeps the files until this one is back.
      sessionStorage.setItem(USE_HERE, '1')
      hooks.reload()
      return
    }
    isAsking.value = true
    waiting?.abort()
    const isHeld = await takeOver()
    isAsking.value = false
    if (isHeld) goOn()
    else wait()
  }

  /** Leaves the files to other tabs, as when this page goes away. */
  function release() {
    stopListening()
    SingleInstance.releaseLock()
  }

  return { elsewhere, unsaved, isAsking, claim, isFree, lose, useHere, release }
}
