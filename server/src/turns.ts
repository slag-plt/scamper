/**
 * @returns a function that does one thing at a time for each `key`, in the order
 *          asked, and answers what `action` does
 */
export function takeTurns() {
  const last = new Map<string, Promise<unknown>>()

  return <T>(key: string, action: () => Promise<T>): Promise<T> => {
    const turn = (last.get(key) ?? Promise.resolve()).then(action)
    // The next one waits for this one, and not for it to succeed.
    const over = turn.then(
      () => undefined,
      () => undefined,
    )
    last.set(key, over)
    void over.then(() => {
      if (last.get(key) === over) last.delete(key)
    })
    return turn
  }
}
