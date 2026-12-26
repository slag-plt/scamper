/** @returns the browser's locks, or undefined on a page that is not secure */
export function locks(): LockManager | undefined {
  return (navigator as { locks?: LockManager }).locks
}

/**
 * Runs `action` with the lock `name`, or not at all if a tab has it. Without locks
 * it always runs, since nothing says what other tabs do.
 */
export async function ifFree(name: string, action: () => Promise<void>): Promise<void> {
  const manager = locks()
  if (manager === undefined) return action()
  await manager.request(name, { ifAvailable: true }, async (lock) => {
    if (lock !== null) await action()
  })
}
