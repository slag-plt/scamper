// What a page and the server say about who may open a file (#903). Only types, which
// is all that the server may import from here.

/** What someone may do with a file. Its owner may do more: rename, delete, share. */
export type Access = 'edit' | 'view'

/** Who a file is shared with, for its owner. */
export interface Sharing {
  /** The secret part of each link there is. Whoever is signed in can follow it. */
  links: Partial<Record<Access, string>>
  /** Those who have followed one, the first of them first. */
  members: Member[]
}

export interface Member {
  id: string
  name: string
  access: Access
}

/** Someone else's file, for whoever it is shared with. */
export interface SharedFile {
  /** It keeps this when its owner renames it. */
  id: string
  name: string
  /** What its owner is called. */
  owner: string
  access: Access
}

/** Where a link leads: to one's own file, or to someone else's. */
export type Linked = { kind: 'mine'; name: string } | ({ kind: 'shared' } & SharedFile)
