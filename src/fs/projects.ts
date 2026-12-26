// What the browser and the server say to each other about projects (#903). Only types,
// which is all that the server may import from here.

/** What someone may do in a project. */
export type Role = 'owner'

/** A project, as one person sees it in their list. */
export interface ProjectEntry {
  id: string
  name: string
  /** Its owner's name, for people to read. */
  owner: string
  role: Role
  /** Whether it is the one that everyone always has, which stays private. */
  isScratch: boolean
  /** Whether this person has put it out of the way. */
  isArchived: boolean
  /** When a file in it was last saved, or else when it was made. */
  changedAt: string
}

/** Files of a project that are to go into another one. */
export interface ProjectFiles {
  /** The id of the project that has them. */
  project: string
  /** Is left out of their names, as is the slash after it. Empty for none. */
  folder: string
  /** Those to copy, by their full names. */
  names: string[]
  /** One to move, with its history. Only out of one's own Scratch, into a new project. */
  move?: string
}
