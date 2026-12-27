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
  /** When they were last here, to about a day, or null if there is no trace of that. */
  activeAt: string | null
  /** Whether that is because they never signed in, and not because it was too long ago. */
  isUnused: boolean
  /** How many files are in the projects that they own. */
  files: number
}
