/** Lets operations on files run one after the other. */
export class Turns {
  private running: Promise<unknown> | null = null

  /** @returns whether something is running */
  areTaken(): boolean {
    return this.running !== null
  }

  /** Waits until nothing is running. */
  async idle(): Promise<void> {
    while (this.running !== null) {
      try {
        await this.running
      } catch {
        // For whoever started it.
      }
    }
  }

  /**
   * Runs `operation` once nothing else is running, and makes others wait for it.
   *
   * Without any wait if nothing is: a save made while the page closes has to send
   * its request at once.
   */
  async take<T>(operation: () => Promise<T>): Promise<T> {
    while (this.running !== null) await this.idle()
    const running = operation()
    this.running = running
    try {
      return await running
    } finally {
      this.running = null
    }
  }
}
