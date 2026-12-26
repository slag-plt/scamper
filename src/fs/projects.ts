// What the browser and the server say to each other about projects (#903). Only types,
// which is all that the server may import from here.

/** What someone may do with the files of a project. */
export type Access = 'edit' | 'view'

/** What someone is in a project. Only its owner may share, rename and delete it. */
export type Role = 'owner' | Access

/** A project, as one person sees it in their list. */
export interface ProjectEntry {
  id: string
  name: string
  /** Its owner's name, for people to read. */
  owner: string
  role: Role
  /** The names of everyone else who has it, its owner first. */
  others: string[]
  /** Whether it is the one that everyone always has, which stays private. */
  isScratch: boolean
  /** Whether this person has put it out of the way. */
  isArchived: boolean
  /** When a file in it was last saved, or else when it was made. */
  changedAt: string
}

/** Whom a project is shared with, for its owner. */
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
