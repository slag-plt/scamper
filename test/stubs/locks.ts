/** The subset of `LockGrantedCallback` that is used here. */
type Granted<T> = (lock: Lock | null) => T | PromiseLike<T>

/** Someone who has a lock. */
interface Holder {
  /** Settles once they give it back, or lose it. */
  done: Promise<unknown>
  /** Tells them that it was taken from them. */
  onStolen: () => void
}

const aborted = () => new DOMException('The lock request is aborted', 'AbortError')

/**
 * A stand-in for `navigator.locks`: the holder keeps a name until the promise it
 * returns settles, or until someone steals it. Whoever asks for it meanwhile waits, or
 * gets nothing with `ifAvailable`.
 */
export class FakeLocks {
  private readonly held = new Map<string, Holder>()

  /** Installs one as this page's, for the tabs that a test opens in it. */
  static install(): FakeLocks {
    const locks = new FakeLocks()
    Object.defineProperty(navigator, 'locks', { value: locks, configurable: true })
    return locks
  }

  static uninstall(): void {
    // @ts-expect-error -- jsdom has no `locks`; removing the stub restores that.
    delete navigator.locks
  }

  /** Has another tab hold `name`, until the returned function is called. */
  hold(name: string): () => void {
    let giveBack!: () => void
    const done = new Promise<void>((resolve) => { giveBack = resolve })
    const holder = { done, onStolen: giveBack }
    this.held.set(name, holder)
    return () => {
      if (this.held.get(name) === holder) this.held.delete(name)
      giveBack()
    }
  }

  isHeld(name: string): boolean {
    return this.held.has(name)
  }

  /** @returns every name that is held */
  names(): string[] {
    return [...this.held.keys()]
  }

  async request<T>(
    name: string,
    ...rest: [Granted<T>] | [LockOptions, Granted<T>]
  ): Promise<T> {
    const [options, callback] = rest.length === 1 ? [{}, rest[0]] : rest
    const { ifAvailable, signal, steal } = options
    if (steal === true) {
      const holder = this.held.get(name)
      this.held.delete(name)
      holder?.onStolen()
    }
    for (let holder; (holder = this.held.get(name)) !== undefined;) {
      if (ifAvailable === true) return callback(null)
      await holder.done
      if (signal?.aborted === true) throw aborted()
    }
    const result = Promise.resolve(callback({ name, mode: 'exclusive' }))
    return new Promise<T>((resolve, reject) => {
      const giveBack = this.hold(name)
      const holder = this.held.get(name)
      if (holder !== undefined) {
        holder.onStolen = () => {
          giveBack()
          reject(aborted())
        }
      }
      result.finally(giveBack).then(resolve, reject)
    })
  }
}
