// What administrators see (#920). Only types, which is all that the server may import from
// here.

/** An account, in the list of all of them. */
export interface AccountEntry {
  id: string
  name: string
  email: string
  isInstructor: boolean
  isAdministrator: boolean
  createdAt: string
  /** When they last signed in, or null if there is no trace of that. */
  signedInAt: string | null
  /** Whether that is because they never did, and not because it was too long ago. */
  isUnused: boolean
  /** How many files are in the projects that they own. */
  files: number
  /** How large those are together. */
  bytes: number
}
