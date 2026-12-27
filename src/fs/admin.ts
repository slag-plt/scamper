// What administrators see (#920). Only types, which is all that the server may import from
// here.

import type { Member, ProjectEntry } from './projects'

/** Whom an account is for. */
export interface Person {
  name: string
  /** The address that they sign in with. */
  email: string
}

/** An account, in the list of all of them. */
export interface AccountEntry extends Person {
  id: string
  isInstructor: boolean
  isAdministrator: boolean
  createdAt: string
  /** When they were last here, to about a day, or null if there is no trace of that. */
  activeAt: string | null
  /** Whether that is because they never signed in, and not because it was too long ago. */
  isUnused: boolean
  /** How many files are in the projects that they own. */
  files: number
}

/**
 * An account with all that there is to know about it. Not the password, of which only a
 * hash is stored.
 */
export interface AccountDetail extends AccountEntry {
  /** When it was last changed, such as its name. */
  updatedAt: string
  /** In how many browsers they are signed in. */
  sessions: number
  projects: number
  /** How large those files are together, in bytes. */
  size: number
  /** How many files have a history, also deleted ones, and how many versions they have. */
  histories: number
  snapshots: number
}

/** A project of an account, as its owner has it in their list. */
export interface AccountProject extends ProjectEntry {
  /** Everyone else who has it, and what they may do. */
  members: Member[]
  /** How many files its owner sees in it. */
  files: number
}

/** What goes with some accounts if they are deleted, and what stays. */
export interface Deletion {
  projects: number
  files: number
  labs: number
  /** The names of the others who run those labs, for whom they are gone too. */
  labStaff: string[]
  /** The projects that others may edit too, and the name of whose each is then. */
  staying: { name: string; heir: string }[]
}
