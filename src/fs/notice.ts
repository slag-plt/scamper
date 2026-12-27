/**
 * What the administrators of a server tell everyone who has a page of it open (#920): one
 * line of text, which is all that it ever is.
 */
export interface Notice {
  text: string
  /** Since when. */
  at: string
  /** When it ends by itself, or null if it does not. */
  endsAt: string | null
}
