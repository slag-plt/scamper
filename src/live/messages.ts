// What a page and the server say about an open file besides its edits (#902). Each
// is sent as JSON, as a "stateless" message of Hocuspocus's. Only types, which is
// all that the server may import from here.

/** From the server, to every page that has the file open unless it says otherwise. */
export type ServerMessage =
  /** The database holds everything in `snapshot`, a Yjs snapshot in base64. */
  | { is: 'stored'; snapshot: string; fingerprint: string }
  /** What was edited could not be stored. The server goes on trying. */
  | { is: 'unstored' }
  /** What the file is called now. Also said to each page that comes, or comes back. */
  | { is: 'renamed'; name: string }
  /**
   * Its project has other files now, or other names for them, or other people have it.
   * What exactly is for the page to ask.
   */
  | { is: 'project-changed' }
  /**
   * To the page that asked with number `n`: whether all that the server has is stored.
   * It may not have every edit of the page yet, which only `snapshot` tells.
   */
  | { is: 'answer'; n: number; isStored: boolean }
  /**
   * To a page that watches a lab (#904), each time that it says that it is here. Nobody
   * else is told, and it might get nothing for so long that it took its connection for dead.
   */
  | { is: 'watching' }

/**
 * From a page: store the file now rather than soon. `forced` also keeps a version of
 * it in the history, unless nothing has changed since the last.
 */
export interface PageMessage {
  is: 'store'
  n: number
  version: 'due' | 'forced'
}

/** The file is in another project than the page shows, whose id follows. */
export type Moved = `moved:${string}`

/** @returns the project that a file has moved to, or null if `why` is something else */
export function movedTo(why: string): string | null {
  return why.startsWith('moved:') ? why.slice('moved:'.length) : null
}

/** Why the server closes a file for a page, or does not open it. */
export type Closed =
  /** It was deleted. */
  | 'gone'
  /**
   * The file has another document by now, or none, or this page may do more or less with
   * it than before. Asking for it again tells.
   */
  | 'replaced'
  | Moved
  /** The page sent what a file of text cannot hold. */
  | 'refused'
  /** Files are not edited live here. */
  | 'off'
  /** The file cannot be loaded right now. */
  | 'unavailable'
