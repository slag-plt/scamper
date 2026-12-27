// The administrator's side of accounts. There is no self-service sign-up and no
// mail, so this is how anyone gets in:
//
//   npm run account -- create ada@example.edu "Ada Lovelace"
//   npm run account -- reset ada@example.edu
//   npm run account -- list
//   npm run account -- delete ada@example.edu
//
// Against the compose stack, the same commands run inside the container:
//
//   docker compose exec server node_modules/.bin/tsx server/src/admin.ts list
//
// It talks to the database directly rather than to the running server, so nobody has
// to be signed in. That makes the first administrator, who can do the rest on a page
// (#920, admin-routes.ts).

import { createAuth } from './auth'
import { connect } from './db'
import { authBaseUrl, authSecret, databaseUrl } from './env'
import { EventLog } from './event-log'
import {
  accountOf,
  changeAddress,
  createAccount,
  renameAccount,
  resetPassword,
  setRole,
} from './accounts'
import { MariaDbAccounts } from './mariadb-accounts'

const USAGE = `Usage:
  account create <email> <name> [password]   make an account
  account reset  <email> [password]          set a new password, ending sessions
  account rename <email> <name>              change the name shown for an account
  account chemail <email> <new email>        change the address they sign in with
  account list                               every account
  account info   <email>                     everything held about one account
  account instructor <email> on|off          whether an account may run labs
  account administrator <email> on|off       whether it may administer the server
  account delete <email>                     remove an account and its files

\`chpwd\` is accepted for \`reset\`, matching scripts/server/user-chpwd.

A password is generated when not given. It is shown once and cannot be read
back afterwards -- only replaced -- so pass it on before closing the terminal.`

/** Prints the credential an administrator has to hand over, set apart. */
function announce(email: string, password: string): void {
  console.log('')
  console.log(`  email:    ${email}`)
  console.log(`  password: ${password}`)
  console.log('')
  console.log('Give these to their owner directly. This is the only time the')
  console.log('password is shown.')
}

async function main(): Promise<number> {
  // Typed as possibly-absent because they are: `noUncheckedIndexedAccess` is
  // off, so without this TypeScript reads every argument as a definite string
  // and calls the checks below dead code.
  const argv: (string | undefined)[] = process.argv.slice(2)
  const [command, ...args] = argv

  if (command === undefined || command === 'help' || command === '--help') {
    console.log(USAGE)
    return command === undefined ? 1 : 0
  }

  // Configuration is read before anything else so a missing variable is a
  // sentence rather than a stack trace -- and so the answer, which is usually
  // "you meant to run this against the container", is on screen with it.
  let db
  let auth
  try {
    db = connect(databaseUrl())
    auth = createAuth(db.pool, authSecret(), authBaseUrl())
  } catch (error) {
    console.error(error instanceof Error ? error.message : String(error))
    console.error(
      '\nRunning against the compose stack? The database is not reachable ' +
        'from\nthe host by design. Use the scripts, which go through the ' +
        'container:\n  scripts/server/user-list',
    )
    return 1
  }

  try {
    switch (command) {
      case 'create': {
        const [email, name, password] = args
        if (email === undefined || name === undefined) {
          console.error('create needs an email address and a name.')
          return 1
        }
        const created = await createAccount(auth, email, name, password)
        announce(created.email, created.password)
        return 0
      }

      case 'reset':
      case 'chpwd': {
        const [email, password] = args
        if (email === undefined) {
          console.error('reset needs an email address.')
          return 1
        }
        const reset = await resetPassword(auth, await accountOf(auth, email), password)
        console.log(`Signed out every session for ${email}.`)
        announce(email, reset)
        return 0
      }

      case 'rename': {
        const [email, name] = args
        if (email === undefined || name === undefined) {
          console.error('rename needs an email address and a new name.')
          return 1
        }
        const kept = await renameAccount(auth, await accountOf(auth, email), name)
        console.log(`${email} is now shown as "${kept}".`)
        return 0
      }

      case 'chemail': {
        const [email, to] = args
        if (email === undefined || to === undefined) {
          console.error('chemail needs an email address and a new one.')
          return 1
        }
        const id = await accountOf(auth, email)
        const changed = await changeAddress(auth, id, to)
        if (changed.email === changed.before) {
          console.log(`They sign in as ${changed.email} already.`)
          return 0
        }
        await new EventLog(db.sql).note(
          { kind: 'changed-address', subjectId: id, detail: changed.before })
        console.log(`Whoever was ${changed.before} signs in as ${changed.email} from now on,`)
        console.log('with the same password. Tell them, since nobody else does.')
        return 0
      }

      case 'info': {
        const [email] = args
        if (email === undefined) {
          console.error('info needs an email address.')
          return 1
        }
        const id = await accountOf(auth, email)
        const account = await new MariaDbAccounts(db.sql, auth).describe(id)
        if (account === undefined) throw new Error(`${email} was deleted just now.`)
        console.log(`  email:      ${account.email}`)
        console.log(`  name:       ${account.name}`)
        console.log(`  id:         ${account.id}`)
        console.log(`  instructor: ${account.isInstructor ? 'yes' : 'no'}`)
        console.log(`  admin:      ${account.isAdministrator ? 'yes' : 'no'}`)
        console.log(`  created:    ${account.createdAt}`)
        console.log(`  updated:    ${account.updatedAt}`)
        console.log(`  signed in:  ${account.sessions.toString()} session(s)`)
        console.log(`  projects:   ${account.projects.toString()}`)
        console.log(`  files:      ${account.files.toString()}`)
        console.log(`  size:       ${account.size.toString()} bytes`)
        console.log(
          `  history:    ${account.snapshots.toString()} version(s) across ` +
            `${account.histories.toString()} file(s)`,
        )
        // Said plainly rather than omitted: an administrator looking for a
        // password here should leave knowing why there is none to find.
        console.log('  password:   stored as a hash, so it cannot be shown.')
        console.log('              `account chpwd` sets a new one.')
        return 0
      }

      case 'list': {
        const accounts = await new MariaDbAccounts(db.sql, auth).list()
        if (accounts.length === 0) {
          console.log('No accounts yet. Make one with `account create`.')
          return 0
        }
        for (const account of accounts) {
          console.log(
            `${account.email}\t${account.name}\t${account.createdAt}` +
              (account.isInstructor ? '\tinstructor' : '') +
              (account.isAdministrator ? '\tadministrator' : ''),
          )
        }
        return 0
      }

      case 'instructor':
      case 'administrator': {
        const [email, is] = args
        if (email === undefined || (is !== 'on' && is !== 'off')) {
          console.error(`${command} needs an email address, and then on or off.`)
          return 1
        }
        await setRole(auth, db.sql, await accountOf(auth, email), command, is === 'on')
        const what = command === 'instructor' ? 'run labs' : 'administer this server'
        console.log(
          is === 'on'
            ? `${email} may ${what}.`
            : `${email} may not ${what} any more, and is signed out everywhere.`,
        )
        return 0
      }

      case 'delete': {
        const [email] = args
        if (email === undefined) {
          console.error('delete needs an email address.')
          return 1
        }
        await new MariaDbAccounts(db.sql, auth).remove(await accountOf(auth, email))
        console.log(`Removed ${email}, along with their files and history.`)
        return 0
      }

      default:
        console.error(`Unknown command: ${command}\n`)
        console.error(USAGE)
        return 1
    }
  } catch (error) {
    console.error(error instanceof Error ? error.message : String(error))
    return 1
  } finally {
    // BetterAuth checks its tables as soon as it is made, and would complain if the
    // database closes meanwhile. What it finds, it says by itself.
    const { checkSchema } = await auth.$context
    await checkSchema?.()?.catch(() => undefined)
    db.pool.end()
  }
}

process.exitCode = await main()
