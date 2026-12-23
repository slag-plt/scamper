/**
 * Values sorted into sets that can be joined but not taken apart: a union-find,
 * or disjoint-set forest. A value that has not been joined to another is in a
 * set of its own.
 *
 * Each value leads to another in its set, up to the set's leader. `find`
 * shortens the way there for the next time ("path splitting").
 *
 * N.B., it is usual to put the smaller set below the larger as well. That made
 * `equals`, the only user, slower: it has another map to keep.
 */
export class UnionFind<T> {
  /** What each value leads to. A leader has no entry. */
  private readonly parents = new Map<T, T>()

  /** @returns the leader of the set that `x` is in. */
  find(x: T): T {
    for (
      let next = this.parents.get(x);
      next !== undefined;
      next = this.parents.get(x)
    ) {
      const after = this.parents.get(next)
      if (after !== undefined) {
        this.parents.set(x, after)
      }
      x = next
    }
    return x
  }

  /**
   * Joins the sets that `x` and `y` are in.
   * @returns false if they were in the same set already.
   */
  union(x: T, y: T): boolean {
    const a = this.find(x)
    const b = this.find(y)
    if (a === b) {
      return false
    }
    this.parents.set(a, b)
    return true
  }
}
