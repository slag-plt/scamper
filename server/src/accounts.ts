// Accounts, made by hand.
//
// There is no mail server and no self-service sign-up: an administrator creates
// each account and passes the password to the person out of band. They can change
// it themselves (`YourAccount.vue`), which takes the present one, so a
// forgotten password is another visit to the administrator. That is a
// deliberate constraint, not a gap waiting to be filled -- every route that
// would normally send mail (verification, reset links) needs a mail transport
// this deployment does not have, and a reset link is only as trustworthy as the
// mailbox it lands in.
//
// The administrators' page (#920, `admin-routes.ts`) and the scripts (`admin.ts`) both
// change accounts by `MariaDbAccounts`, which does so with what is here and has the log
// note it.
//
// These use BetterAuth's own internals rather than its HTTP routes, because the
// public sign-up route is turned off (`disableSignUp`). Going through
// `internalAdapter` and `password.hash` means the rows written here are exactly
// the rows a sign-up would have written -- same hashing, same shape -- so
// signing in cannot tell the difference.

import { randomInt } from 'node:crypto'

import type { ResultSetHeader, RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { Deletion, Person } from '../../src/fs/admin'
import type { Auth } from './auth'
import { NAMES_PEOPLE } from './event-log'
import { DUPLICATE_KEY, isSqlError, retrying, transact } from './sql'

/** BetterAuth's name for an email-and-password account. */
const CREDENTIAL_PROVIDER = 'credential'

/**
 * The alphabet generated passwords are drawn from.
 *
 * No `0`/`O`, `1`/`l`/`I`, `5`/`S`, or `8`/`B`: these get read aloud, written
 * on paper, and typed by someone who did not choose them, and a password that
 * cannot be transcribed is a support request.
 */
const ALPHABET = 'abcdefghijkmnpqrstuvwxyzACDEFGHJKLMNPQRTUVWXYZ2346799'

/** How many characters a generated password gets. */
const PASSWORD_LENGTH = 16

/**
 * @returns a password suitable for handing to someone
 *
 * `randomInt` rather than `Math.random`, and rejection-free because the
 * alphabet's length divides the range it draws from evenly enough for
 * `randomInt` to handle the bias itself. Sixteen characters of this alphabet is
 * about 91 bits, which is far past anything worth guessing.
 */
export function generatePassword(): string {
  let password = ''
  for (let i = 0; i < PASSWORD_LENGTH; i++) {
    password += ALPHABET[randomInt(ALPHABET.length)]
  }
  return password
}

// ---------- names and addresses ----------

/** What BetterAuth takes for an address when someone signs in with it. */
const ADDRESS =
  /^(?:[a-z0-9_'+-]+\.)*[a-z0-9_'+-]*[a-z0-9_+-]@(?:[a-z0-9][a-z0-9-]*\.)+[a-z]{2,}$/i

/** As in the database. */
export const MAX_ADDRESS_LENGTH = 255

/** Names stand in tables, and beside a cursor. */
const MAX_NAME_LENGTH = 100

/**
 * What no name can have, since people choose their own: line breaks and other control
 * characters, which could write rows of their own into the list that an administrator
 * prints, and those that turn around the text beside them.
 */
const CONTROLS = /[\p{Cc}\p{Zl}\p{Zp}\p{Bidi_Control}]/u
/** What can be in a name, as in Persian or in an emoji, but cannot be seen by itself. */
const INVISIBLE = /\p{Default_Ignorable_Code_Point}/gu
const VISIBLE = /[\p{L}\p{N}\p{P}\p{S}]/u

/** @returns whether `text` has none of those controls, and something that can be seen */
export const isPlainLine = (text: string): boolean =>
  !CONTROLS.test(text) && VISIBLE.test(text.replace(INVISIBLE, ''))

/** Why there can be no account with a certain name or address. */
export class AccountProblem extends Error {
  /** @param existingId the account that has that address already, if that is why */
  constructor(message: string, readonly existingId?: string) {
    super(message)
  }
}

/** @returns `person` as their account will have them */
export const tidied = ({ name, email }: Person): Person =>
  ({ name: name.trim(), email: email.trim().toLowerCase() })

/** @returns why nobody can have that name, or null if somebody can */
function problemWithName(name: string): string | null {
  if (name === '' || name.length > MAX_NAME_LENGTH) {
    return `A name has to be 1 to ${MAX_NAME_LENGTH.toString()} characters long.`
  }
  return isPlainLine(name) ? null : 'A name cannot have line breaks or hidden characters in it.'
}

/**
 * @returns `name` as an account will have it
 * @throws AccountProblem if nobody can have it
 */
export function goodName(name: string): string {
  const trimmed = name.trim()
  const problem = problemWithName(trimmed)
  if (problem !== null) throw new AccountProblem(problem)
  return trimmed
}

/** @returns why nobody can have that address, or null if somebody can */
const problemWithAddress = (email: string) =>
  email.length <= MAX_ADDRESS_LENGTH && ADDRESS.test(email) ? null : 'That is not an email address.'

const problemWith = ({ name, email }: Person) =>
  problemWithAddress(email) ?? problemWithName(name)

const alreadyThere = (email: string) => `There is already an account for ${email}.`

/**
 * @param taken the addresses that have an account, of those of `people` at least
 * @returns why there can be no account for each of `people`, or null where there can
 */
export function problemsWith(people: Person[], taken: string[]): (string | null)[] {
  const seen = new Set<string>()
  return people.map(tidied).map((person) => {
    const { email } = person
    const problem = problemWith(person)
      ?? (taken.includes(email) ? alreadyThere(email) : null)
      ?? (seen.has(email) ? `${email} is there twice.` : null)
    // Not one that is wrong, or nobody would be left without those that have a problem.
    if (problem === null) seen.add(email)
    return problem
  })
}

// ---------- changes, by the administrators' page and by the scripts ----------

/** @throws AccountProblem if somebody other than `id` signs in with the address `email` */
async function refuseTaken(auth: Auth, email: string, id?: string): Promise<void> {
  const { internalAdapter } = await auth.$context
  const existing = await internalAdapter.findUserByEmail(email)
  if (existing !== null && existing.user.id !== id) {
    throw new AccountProblem(alreadyThere(email), existing.user.id)
  }
}

/**
 * Creates an account, and returns its id with the password to give its owner.
 *
 * The address is marked verified because the administrator is the one
 * vouching for it -- there is no mail to confirm it with, and leaving it
 * unverified would only mean a flag nothing ever clears.
 *
 * @param password the password to set, or a generated one if omitted
 * @throws AccountProblem if there can be no such account, as when there is one already
 */
export async function createAccount(
  auth: Auth,
  email: string,
  name: string,
  password = generatePassword(),
): Promise<{ id: string; email: string; password: string }> {
  const ctx = await auth.$context
  const person = tidied({ name, email })
  const problem = problemWith(person)
  if (problem !== null) throw new AccountProblem(problem)

  await refuseTaken(auth, person.email)

  // Which takes the longest, so that nothing is there yet if it fails.
  const hash = await ctx.password.hash(password)
  const user = await retrying(() => ctx.internalAdapter.createUser(
    { ...person, emailVerified: true },
    { method: 'admin' },
  )).catch(async (error: unknown) => {
    // Someone else can have made it meanwhile.
    if (isSqlError(error, DUPLICATE_KEY)) await refuseTaken(auth, person.email)
    throw error
  })
  try {
    await setHash(auth, user.id, hash)
  } catch (error) {
    // Or the address would be taken by an account that nobody can sign in to.
    await ctx.internalAdapter.deleteUser(user.id).catch(() => undefined)
    throw error
  }
  return { id: user.id, email: person.email, password }
}

/** Sets what a password is compared with, also for an account that never had one. */
async function setHash(auth: Auth, userId: string, password: string): Promise<void> {
  const { internalAdapter } = await auth.$context
  await withoutQuery(async () => {
    if ((await internalAdapter.findCredentialAccount(userId)) !== null) {
      await internalAdapter.updatePassword(userId, password)
    } else {
      await internalAdapter.createAccount({
        userId, providerId: CREDENTIAL_PROVIDER, accountId: userId, password,
      })
    }
  })
}

/**
 * @returns what `work` does, which sets a password
 * @throws only the message of what it throws: the error of the database also has the query,
 *         with the hash, and is written to the server's log
 */
export async function withoutQuery<T>(work: () => Promise<T>): Promise<T> {
  try {
    return await work()
  } catch (error) {
    // eslint-disable-next-line preserve-caught-error
    throw new Error(`Could not set a password: ${error instanceof Error ? error.message : ''}`)
  }
}

/** @returns whether an account has that password */
export async function hasPassword(auth: Auth, id: string, typed: string): Promise<boolean> {
  const { internalAdapter, password } = await auth.$context
  const hash = (await internalAdapter.findCredentialAccount(id))?.password
  return hash != null && password.verify({ hash, password: typed })
}

/**
 * @returns the id of the account with this address, which the functions below take
 * @throws if there is none
 */
export async function accountOf(auth: Auth, email: string): Promise<string> {
  const { internalAdapter } = await auth.$context
  const found = await internalAdapter.findUserByEmail(email)
  if (found === null) throw new Error(`There is no account for ${email}.`)
  return found.user.id
}

/** Ends every session of an account. */
export async function endSessions(auth: Auth, id: string): Promise<void> {
  const { internalAdapter } = await auth.$context
  await internalAdapter.deleteUserSessions(id)
}

/**
 * Sets a new password for an existing account, and signs it out everywhere.
 *
 * Ending the sessions matters: the reason to reset a password is usually that
 * someone else might know the old one, and leaving live sessions alone would
 * keep whoever it was signed in.
 *
 * @param password the password to set, or a generated one if omitted
 * @returns that password
 */
export async function resetPassword(
  auth: Auth,
  id: string,
  password = generatePassword(),
): Promise<string> {
  const ctx = await auth.$context
  await setHash(auth, id, await ctx.password.hash(password))
  await endSessions(auth, id)
  return password
}

/**
 * Changes the name shown for an account.
 *
 * @returns the name that they have now
 * @throws AccountProblem if nobody can have that name
 */
export async function renameAccount(auth: Auth, id: string, name: string): Promise<string> {
  const { internalAdapter } = await auth.$context
  const kept = goodName(name)
  await internalAdapter.updateUser(id, { name: kept })
  return kept
}

/**
 * Changes the address that someone signs in with. They keep their password, and stay signed
 * in where they are, since it is still them.
 *
 * @returns the address that they have now, and the one from before, which can be the same
 * @throws AccountProblem if they cannot have it, as when somebody else does
 */
export async function changeAddress(
  auth: Auth,
  id: string,
  email: string,
): Promise<{ email: string; before: string }> {
  const { internalAdapter } = await auth.$context
  const user = await internalAdapter.findUserById(id)
  if (user === null) throw new Error('There is no such account.')
  const { email: address } = tidied({ name: user.name, email })
  const problem = problemWithAddress(address)
  if (problem !== null) throw new AccountProblem(problem)
  if (address === user.email) return { email: address, before: address }

  await refuseTaken(auth, address, id)
  await internalAdapter.updateUser(id, { email: address }).catch(async (error: unknown) => {
    // Someone else can have taken it meanwhile.
    if (isSqlError(error, DUPLICATE_KEY)) await refuseTaken(auth, address, id)
    throw error
  })
  return { email: address, before: user.email }
}

/** What an account can be, or not: the tables with these names have those that are. */
export type AccountRole = 'instructor' | 'administrator'

/**
 * Says whether an account may run labs (#904), or administer the server (#920).
 * @returns whether that is new
 */
export async function setRole(
  sql: SqlPool,
  id: string,
  role: AccountRole,
  isOne: boolean,
): Promise<boolean> {
  const [{ affectedRows }] = await sql.query<ResultSetHeader>(
    isOne
      ? `INSERT IGNORE INTO ${role}s (user_id) VALUES (?)`
      : `DELETE FROM ${role}s WHERE user_id = ?`,
    [id],
  )
  return affectedRows > 0
}

// ---------- deleting ----------

/**
 * Deletes an account for good, with all that goes with it (see schema.sql), or nothing of
 * that if it fails. Each of its projects that others may edit goes to whoever of them joined
 * first, and the rest are deleted.
 *
 * Its sessions should have ended before. A page that is open could be given a new Scratch
 * project otherwise, which the account cannot be deleted with.
 * @returns whether there was such an account
 */
export function deleteAccount(sql: SqlPool, userId: string): Promise<boolean> {
  return transact(sql, async (connection) => {
    await connection.query(
      `UPDATE projects JOIN project_members AS heir ON heir.project_id = id
          SET owner_id = heir.user_id
        WHERE owner_id = ? AND access = 'edit' AND NOT EXISTS (
          SELECT 1 FROM project_members AS earlier
           WHERE earlier.project_id = id AND earlier.access = 'edit'
             AND (earlier.joined_at, earlier.user_id) < (heir.joined_at, heir.user_id))`,
      [userId],
    )
    // Nobody is both an owner and a member.
    await connection.query(
      `DELETE project_members FROM project_members JOIN projects ON id = project_id
        WHERE user_id = owner_id`,
    )
    await connection.query('DELETE FROM projects WHERE owner_id = ?', [userId])
    // What else they did stays in the log, without saying who it was.
    await connection.query(
      'UPDATE events SET name = NULL, detail = NULL WHERE subject_id = ? AND kind IN (?)',
      [userId, NAMES_PEOPLE],
    )
    // With its sessions and its password, which are BetterAuth's.
    const [{ affectedRows }] =
      await connection.query<ResultSetHeader>('DELETE FROM user WHERE id = ?', [userId])
    return affectedRows > 0
  })
}

/**
 * @param ids at least one
 * @returns what deleting all of these accounts does. A project goes on to the next who may
 *          edit it if the one before is deleted as well.
 */
export async function deletionOf(sql: SqlPool, ids: string[]): Promise<Deletion> {
  const [projects] = await sql.query<RowDataPacket[]>(
    `SELECT name, (SELECT COUNT(*) FROM files WHERE project_id = projects.id) AS files,
            (SELECT user.name FROM project_members JOIN user ON user.id = user_id
              WHERE project_id = projects.id AND access = 'edit' AND user_id NOT IN (?)
              ORDER BY joined_at, user_id LIMIT 1) AS heir
       FROM projects WHERE owner_id IN (?) ORDER BY name, id`,
    [ids, ids],
  )
  const [[{ labs }]] = await sql.query<RowDataPacket[]>(
    'SELECT COUNT(*) AS labs FROM labs WHERE owner_id IN (?)', [ids])
  const [staff] = await sql.query<RowDataPacket[]>(
    `SELECT DISTINCT user.id, user.name
       FROM labs JOIN lab_staff ON lab_id = labs.id
       JOIN instructors ON instructors.user_id = lab_staff.user_id
       JOIN user ON user.id = lab_staff.user_id
      WHERE owner_id IN (?) AND user.id NOT IN (?) ORDER BY user.name, user.id`,
    [ids, ids],
  )
  const going = projects.filter(({ heir }) => heir === null)
  return {
    projects: going.length,
    files: going.reduce((sum, { files }) => sum + Number(files), 0),
    labs: Number(labs),
    labStaff: staff.map(({ name }) => name as string),
    staying: projects.filter(({ heir }) => heir !== null)
      .map(({ name, heir }) => ({ name: name as string, heir: heir as string })),
  }
}
