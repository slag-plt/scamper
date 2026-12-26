// Who else has an open file open (#903). Only types, which is all that the server may
// import from here.

/** Someone who has a file open, as the server tells it to everyone else who has. */
export interface Person {
  id: string
  name: string
  /** The color of their cursor, and of what is behind their name in white. */
  color: string
  /** The color of what they have selected. */
  colorLight: string
}

/**
 * What a page is told about each page that has the file open: Yjs's "awareness". Yjs
 * itself never stores it.
 */
export interface Presence {
  user?: Person
  /** Where they are in the text, as y-codemirror.next has it. */
  cursor?: unknown
  /** Goes up as they type, which may not move their cursor. */
  edits?: number
}
