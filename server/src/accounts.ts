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
// These use BetterAuth's own internals rather than its HTTP routes, because the
// public sign-up route is turned off (`disableSignUp`). Going through
// `internalAdapter` and `password.hash` means the rows written here are exactly
// the rows a sign-up would have written -- same hashing, same shape -- so
// signing in cannot tell the difference.

import { randomInt } from 'node:crypto'

import type { RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { Auth } from './auth'
import { transact } from './sql'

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

/** What an administrator sees about an account. */
export interface AccountSummary {
  email: string
  name: string
  createdAt: Date
}

/**
 * Everything an administrator can learn about one account.
 *
 * Everything *except* the password, which is not stored and so cannot be shown:
 * `account` holds a hash, and a hash is not reversible by design. The honest
 * answer to "what is their password" is to set a new one and hand it over --
 * `resetPassword`, which is what the `chpwd` script does.
 */
export interface AccountDetail extends AccountSummary {
  id: string
  /** Whether they may run labs (#904). */
  isInstructor: boolean
  /** Whether they may administer the server (#920). */
  isAdministrator: boolean
  emailVerified: boolean
  updatedAt: Date
  /** How many sessions are live, i.e. on how many machines they are signed in. */
  sessions: number
  files: number
  /** Files with a recorded history, including deleted ones still recoverable. */
  histories: number
  snapshots: number
}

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

/** Why nobody can have a certain name. */
export class AccountProblem extends Error {}

/**
 * @returns `name` as an account will have it
 * @throws AccountProblem if nobody can have it
 */
export function goodName(name: string): string {
  const trimmed = name.trim()
  if (trimmed === '' || trimmed.length > MAX_NAME_LENGTH) {
    throw new AccountProblem(
      `A name has to be 1 to ${MAX_NAME_LENGTH.toString()} characters long.`)
  }
  if (CONTROLS.test(trimmed) || !VISIBLE.test(trimmed.replace(INVISIBLE, ''))) {
    throw new AccountProblem('A name cannot have line breaks or hidden characters in it.')
  }
  return trimmed
}

/**
 * Creates an account and returns the password to give its owner.
 *
 * The address is marked verified because the administrator is the one
 * vouching for it -- there is no mail to confirm it with, and leaving it
 * unverified would only mean a flag nothing ever clears.
 *
 * @param password the password to set, or a generated one if omitted
 * @throws if an account with this address already exists
 */
export async function createAccount(
  auth: Auth,
  email: string,
  name: string,
  password = generatePassword(),
): Promise<{ email: string; password: string }> {
  const ctx = await auth.$context

  const existing = await ctx.internalAdapter.findUserByEmail(email)
  if (existing !== null) {
    throw new Error(`There is already an account for ${email}.`)
  }

  const user = await ctx.internalAdapter.createUser(
    { email, name, emailVerified: true },
    { method: 'admin' },
  )
  await ctx.internalAdapter.createAccount({
    userId: user.id,
    providerId: CREDENTIAL_PROVIDER,
    accountId: user.id,
    password: await ctx.password.hash(password),
  })

  return { email, password }
}

/**
 * Sets a new password for an existing account, and signs it out everywhere.
 *
 * Ending the sessions matters: the reason to reset a password is usually that
 * someone else might know the old one, and leaving live sessions alone would
 * keep whoever it was signed in.
 *
 * @param password the password to set, or a generated one if omitted
 * @throws if there is no account with this address
 */
export async function resetPassword(
  auth: Auth,
  email: string,
  password = generatePassword(),
): Promise<{ email: string; password: string }> {
  const ctx = await auth.$context

  const found = await ctx.internalAdapter.findUserByEmail(email)
  if (found === null) {
    throw new Error(`There is no account for ${email}.`)
  }

  await ctx.internalAdapter.updatePassword(
    found.user.id,
    await ctx.password.hash(password),
  )
  await ctx.internalAdapter.deleteUserSessions(found.user.id)

  return { email, password }
}

/**
 * Changes the name shown for an account. The address is the identifier and is
 * left alone: it is what they sign in with.
 *
 * @throws if there is no account with this address
 */
export async function renameAccount(
  auth: Auth,
  email: string,
  name: string,
): Promise<AccountSummary> {
  const ctx = await auth.$context

  const found = await ctx.internalAdapter.findUserByEmail(email)
  if (found === null) {
    throw new Error(`There is no account for ${email}.`)
  }

  await ctx.internalAdapter.updateUser(found.user.id, { name })
  return { email, name, createdAt: found.user.createdAt }
}

/** What an account can be, or not: the tables with these names have those that are. */
export type AccountRole = 'instructor' | 'administrator'

/**
 * Says whether an account may run labs (#904), or administer the server (#920). Whoever may
 * not is signed out everywhere, so that a page of theirs gets nothing more to show.
 *
 * @throws if there is no account with this address
 */
export async function setRole(
  auth: Auth,
  sql: SqlPool,
  email: string,
  role: AccountRole,
  isOne: boolean,
): Promise<void> {
  const ctx = await auth.$context

  const found = await ctx.internalAdapter.findUserByEmail(email)
  if (found === null) {
    throw new Error(`There is no account for ${email}.`)
  }

  if (isOne) {
    await sql.query(
      `INSERT INTO ${role}s (user_id) VALUES (?) ON DUPLICATE KEY UPDATE user_id = user_id`,
      [found.user.id],
    )
  } else {
    await sql.query(`DELETE FROM ${role}s WHERE user_id = ?`, [found.user.id])
    await ctx.internalAdapter.deleteUserSessions(found.user.id)
  }
}

/**
 * Everything held about one account, for an administrator answering "what is
 * going on with this student".
 *
 * The counts come from our own tables rather than BetterAuth's, which is why
 * this needs the pool as well: how many files someone has is usually the
 * question behind the question.
 *
 * @returns the account, or null if there is none with this address
 */
export async function describeAccount(
  auth: Auth,
  sql: SqlPool,
  email: string,
): Promise<AccountDetail | null> {
  const ctx = await auth.$context

  const found = await ctx.internalAdapter.findUserByEmail(email)
  if (found === null) return null
  const { user } = found

  const sessions = await ctx.internalAdapter.listSessions(user.id)
  const [rows] = await sql.query<RowDataPacket[]>(
    `SELECT
       (SELECT COUNT(*) FROM projects p JOIN files f ON f.project_id = p.id
         WHERE p.owner_id = ?) AS files,
       (SELECT COUNT(*) FROM projects p JOIN histories h ON h.project_id = p.id
         WHERE p.owner_id = ?) AS histories,
       (SELECT COUNT(*) FROM projects p JOIN histories h ON h.project_id = p.id
          JOIN snapshots s ON s.history_id = h.id
         WHERE p.owner_id = ?) AS snapshots,
       EXISTS (SELECT 1 FROM instructors WHERE user_id = ?) AS is_instructor,
       EXISTS (SELECT 1 FROM administrators WHERE user_id = ?) AS is_administrator`,
    [user.id, user.id, user.id, user.id, user.id],
  )

  return {
    id: user.id,
    email: user.email,
    name: user.name,
    emailVerified: user.emailVerified,
    createdAt: user.createdAt,
    updatedAt: user.updatedAt,
    isInstructor: Boolean(rows[0].is_instructor),
    isAdministrator: Boolean(rows[0].is_administrator),
    sessions: sessions.length,
    files: Number(rows[0].files),
    histories: Number(rows[0].histories),
    snapshots: Number(rows[0].snapshots),
  }
}

/**
 * Removes an account, and with it the person's projects, whose files and histories go
 * with them (see schema.sql). Only a project that others may edit stays, and is then that
 * of the first of them. This is not recoverable. If it fails, it can be tried again.
 *
 * @returns true iff there was an account to remove
 */
export async function deleteAccount(
  auth: Auth,
  sql: SqlPool,
  email: string,
): Promise<boolean> {
  const ctx = await auth.$context

  const found = await ctx.internalAdapter.findUserByEmail(email)
  if (found === null) return false

  // The projects before the account, which cannot go while it has any. The sessions
  // before those, or a page that is open would be given a new Scratch project.
  await ctx.internalAdapter.deleteUserSessions(found.user.id)
  await giveUpProjects(sql, found.user.id)
  await ctx.internalAdapter.deleteUser(found.user.id)
  return true
}

/**
 * Leaves `userId` without any project. Each that others may edit goes to whoever of them
 * joined first, and the rest are deleted.
 */
export async function giveUpProjects(sql: SqlPool, userId: string): Promise<void> {
  await transact(sql, async (connection) => {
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
  })
}
