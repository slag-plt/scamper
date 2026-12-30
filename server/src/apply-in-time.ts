// Yjs applies an edit in one go, during which the server does nothing else. How long that
// takes cannot be told from the edit, and one that somebody made up can take hours (#978).

import * as Y from 'yjs'

/** All that is typed in ten hours without a connection takes a third of a second. */
const MAX_MS = 2000

/** When the edit that is being applied has taken too long. */
let deadline = Infinity
const isLate = () => performance.now() > deadline

// What can take long, Yjs does part by part, with these.
for (const step of ['getMissing', 'integrate', 'delete'] as const) {
  // eslint-disable-next-line @typescript-eslint/unbound-method -- it is given its `this`
  const original = Y.Item.prototype[step] as (...args: unknown[]) => never
  Y.Item.prototype[step] = function (this: Y.Item, ...args: unknown[]) {
    if (isLate()) throw new Error('It takes too long')
    return original.apply(this, args)
  }
}
// eslint-disable-next-line @typescript-eslint/unbound-method -- as above
const { mergeWith } = Y.Item.prototype
Y.Item.prototype.mergeWith = function (this: Y.Item, right: Y.Item) {
  // It only saves room, so it can be left out: what is late fails below.
  return !isLate() && mergeWith.call(this, right)
}

/**
 * Applies an edit, or all that is known of a document.
 * @throws if that takes too long, or Yjs cannot. `document` is of no use any more then.
 */
export function applyInTime(document: Y.Doc, update: Uint8Array, origin?: unknown): void {
  deadline = performance.now() + MAX_MS
  try {
    Y.applyUpdate(document, update, origin)
    if (isLate()) throw new Error('It takes too long')
  } finally {
    deadline = Infinity
  }
}
