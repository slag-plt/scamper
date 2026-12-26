// Which project someone's files are in (#903). A file belongs to a project, and a
// project to someone.

/**
 * @returns the id of the project that `userId` always has. Until the database has
 *          projects, it is the only one, and goes by the id of the account.
 */
export function scratchOf(userId: string): string {
  return userId
}
