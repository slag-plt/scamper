import type { AccountEntry } from '../../fs/admin'

// What the list of accounts shows, and in which order. Free of the DOM, so that it tests by
// itself.

/** Whose accounts to show. */
export type Audience = 'everyone' | 'instructors' | 'administrators'

/** @returns those of `accounts` that are for `audience` and have `search` in name or address */
export function found(
  accounts: readonly AccountEntry[],
  search: string,
  audience: Audience,
): AccountEntry[] {
  const wanted = search.trim().toLowerCase()
  return accounts.filter(({ name, email, isInstructor, isAdministrator }) =>
    (audience !== 'instructors' || isInstructor) &&
    (audience !== 'administrators' || isAdministrator) &&
    [name, email].some((text) => text.toLowerCase().includes(wanted)))
}

/** @returns what an account may do beyond its own work */
export function rolesOf({ isInstructor, isAdministrator }: AccountEntry): string {
  return [isAdministrator && 'Administrator', isInstructor && 'Instructor']
    .filter((role) => role !== false).join(', ')
}

/** What the list shows, and how it is sorted. */
export interface ListView {
  search: string
  audience: Audience
  column: Column
  isReversed: boolean
}

const { compare } = new Intl.Collator('en', { numeric: true })

export type Column = 'name' | 'email' | 'roles' | 'activeAt' | 'files'

/** What puts two accounts in order, by the column that is sorted by. */
const ORDERS: Record<Column, (a: AccountEntry, b: AccountEntry) => number> = {
  name: (a, b) => compare(a.name, b.name),
  email: (a, b) => compare(a.email, b.email),
  roles: (a, b) => compare(rolesOf(a), rolesOf(b)),
  // Those of whom there is no trace come first, as if they were last here long ago.
  activeAt: (a, b) => compare(a.activeAt ?? '', b.activeAt ?? ''),
  files: (a, b) => a.files - b.files,
}

/** @returns `accounts` in the order of `column`, or the other way round, and then by name */
export function sorted(
  accounts: readonly AccountEntry[],
  column: Column,
  isReversed: boolean,
): AccountEntry[] {
  const sign = isReversed ? -1 : 1
  return [...accounts].sort((a, b) => sign * ORDERS[column](a, b) || ORDERS.name(a, b))
}
