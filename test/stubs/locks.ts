/** The subset of `LockGrantedCallback` that is used here. */
type Granted<T> = (lock: Lock | null) => T | PromiseLike<T>

/**
 * A stand-in for `navigator.locks`: the holder keeps a name until the promise it
 * returns settles. Whoever asks for it meanwhile waits, or gets nothing with
 * `ifAvailable`.
 */
export class FakeLocks {
  private readonly held = new Map<string, Promise<unknown>>()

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
    this.held.set(name, new Promise(() => undefined))
    return () => this.held.delete(name)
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
    while (this.held.has(name)) {
      if (options.ifAvailable === true) return callback(null)
      await this.held.get(name)
    }
    const result = Promise.resolve(callback({ name, mode: 'exclusive' }))
    this.held.set(name, result)
    return result.finally(() => { this.held.delete(name) })
  }
}
