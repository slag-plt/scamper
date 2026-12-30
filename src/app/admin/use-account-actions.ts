import { shallowRef, type Ref } from 'vue'

import type { AccountEntry, Deletion, Person } from '../../fs/admin'
import type { ServerAdmin } from '../../fs/server-admin'
import { confirmDeletion } from '../shared/confirm-deletion'
import type { useChanges } from '../shared/use-changes'
import { activeModal, modalConfirm, modalPrompt } from '../web/composables/use-modals'
import { inWords } from '../web/in-words'
import { counted, type Run } from './run'

export type AccountActions = ReturnType<typeof useAccountActions>

/**
 * What an administrator can do with accounts (#920), and what is asked before that.
 * @param admin the server, once somebody is signed in
 * @param refresh asks for what the page shows again, which hides it if one may not see it
 * @param leavePage leaves the page of an account that is gone
 */
export function useAccountActions(
  admin: Readonly<Ref<ServerAdmin | null>>,
  { change: changePage, reportChange }: ReturnType<typeof useChanges>,
  refresh: () => Promise<void>,
  leavePage: () => void,
) {
  /** What is being done to one account after the other, while its dialog is open. */
  const run = shallowRef<Run | null>(null)
  let runs = 0

  function start(wanted: Omit<Run, 'id'>) {
    run.value = { ...wanted, id: ++runs }
  }

  const server = () => {
    if (admin.value === null) throw new Error('Nobody is signed in.')
    return admin.value
  }

  const change = (doing: string, action: (admin: ServerAdmin) => Promise<void>, done: string) =>
    changePage(doing, () => action(server()), done)

  /** @returns why there can be no account for each of `people`, or null where there can */
  async function problemsWith(people: Person[]) {
    try {
      return await server().problemsWith(people)
    } catch (e) {
      void refresh()
      throw e
    }
  }

  function add(people: Person[]) {
    start({
      title: 'Adding accounts',
      done: (accounts) => `Added ${accounts}.`,
      unknown: 'No answer, so there may be an account by now. Try again to get its password.',
      steps: people.map((person) => ({
        person, act: (isAgain) => server().add(person, isAgain),
      })),
    })
  }

  async function resetPasswords(accounts: AccountEntry[]) {
    const isWanted = await modalConfirm({
      title: accounts.length === 1
        ? `Reset the password of ${accounts[0].name}?`
        : `Reset ${counted(accounts.length, 'password')}?`,
      message:
        `Scamper makes a new password for ${namesOf(accounts)}, shows it to you once, and ` +
        'signs them out everywhere. The old one does not work any more.',
      confirmLabel: accounts.length === 1 ? 'Reset Password' : 'Reset Passwords',
      danger: true,
      startsAtCancel: true,
    })
    if (!isWanted) return
    start({
      title: 'Resetting passwords',
      done: (accounts) => `Reset the password of ${accounts}.`,
      unknown: 'No answer, so the old password may not work any more. Try again for a new one.',
      steps: accounts.map((person) => ({
        person, act: () => server().resetPassword(person.id),
      })),
    })
  }

  let isLookingUp = false

  /** Asks whether to delete accounts for good, and says what goes with them. */
  async function isDeletionWanted(accounts: AccountEntry[]): Promise<boolean> {
    // A second click, while the server has not said what goes with them.
    if (isLookingUp) return false
    isLookingUp = true
    let deletion: Deletion
    try {
      deletion = await server().deletionOf(accounts.map(({ id }) => id))
    } catch (e) {
      reportChange('Looking up what would be deleted', e)
      await refresh()
      return false
    } finally {
      isLookingUp = false
    }
    // Whoever has gone on to something else meanwhile is not interrupted.
    if (activeModal.value !== null || run.value !== null) return false
    return accounts.length === 1
      ? confirmDeletion(accounts[0].name, meaningOf(deletion),
          { is: 'their address', text: accounts[0].email })
      : confirmDeletion(counted(accounts.length, 'account'),
          `Those are ${namesOf(accounts)}. ${meaningOf(deletion)}`,
          { is: 'how many', text: accounts.length.toString() })
  }

  /** Deletes accounts in the list. */
  async function removeAll(accounts: AccountEntry[]) {
    if (!(await isDeletionWanted(accounts))) return
    start({
      title: 'Deleting accounts',
      done: (accounts) => `Deleted ${accounts}.`,
      unknown: 'No answer, so it may be deleted by now. Try again to find out.',
      steps: accounts.map((person) => ({
        person, act: async () => {
          await server().remove(person.id)
          return null
        },
      })),
    })
  }

  /** Deletes the account whose page this is. */
  async function remove(account: AccountEntry) {
    if (!(await isDeletionWanted([account]))) return
    await change(`Deleting ${account.name}`, async (admin) => {
      await admin.remove(account.id)
      leavePage()
    }, `Deleted ${account.name}.`)
  }

  async function rename({ id, name }: AccountEntry) {
    const typed = await modalPrompt({
      title: `Rename ${name}`,
      message: 'Enter the name that others see.',
      defaultValue: name,
      confirmLabel: 'Rename',
    })
    const to = typed?.trim() ?? ''
    if (to === '' || to === name) return
    await change(`Renaming ${name}`, (admin) => admin.rename(id, to), `${name} is now called ${to}.`)
  }

  async function changeAddress({ id, name, email }: AccountEntry) {
    const typed = await modalPrompt({
      title: `Change the address of ${name}`,
      message:
        'Enter the email address that they sign in with from then on. The password stays the ' +
        'same, and they stay signed in. Tell them, since Scamper sends no mail.',
      defaultValue: email,
      confirmLabel: 'Change Address',
    })
    // As the server keeps it.
    const to = typed?.trim().toLowerCase() ?? ''
    if (to === '' || to === email) return
    await change(
      `Changing the address of ${name}`,
      (admin) => admin.changeAddress(id, to),
      `${name} signs in as ${to} now.`,
    )
  }

  const makeInstructor = ({ id, name }: AccountEntry) => change(
    `Making ${name} an instructor`,
    (admin) => admin.setInstructor(id, true),
    `${name} may run labs now.`,
  )

  async function endInstructor({ id, name, isAdministrator }: AccountEntry) {
    const isWanted = await modalConfirm({
      title: `Should ${name} not run labs any more?`,
      message:
        'They do not see the projects of any lab then' +
        `${isAdministrator ? '' : ', and are signed out everywhere'}. Their ` +
        'labs stay as they are, and are there again if you make them an instructor later.',
      confirmLabel: 'End Running Labs',
      danger: true,
      startsAtCancel: true,
    })
    if (!isWanted) return
    await change(
      `Changing ${name}`,
      (admin) => admin.setInstructor(id, false),
      `${name} may not run labs any more${isAdministrator ? '' : ', and is signed out'}.`,
    )
  }

  async function signOut({ id, name }: AccountEntry) {
    const isWanted = await modalConfirm({
      title: `Sign out ${name} everywhere?`,
      message: 'They have to sign in again in every browser, with the same password as before.',
      confirmLabel: 'Sign Out Everywhere',
      startsAtCancel: true,
    })
    if (!isWanted) return
    await change(
      `Signing out ${name}`, (admin) => admin.signOut(id), `${name} is signed out everywhere.`)
  }

  return {
    run, problemsWith, add, resetPasswords, removeAll, remove, rename, changeAddress,
    makeInstructor, endInstructor, signOut,
  }
}

const namesOf = (accounts: AccountEntry[]) => inWords(accounts.map(({ name }) => name))

/** @returns what goes with the accounts that are deleted, and what stays */
function meaningOf({ projects, files, labs, labStaff, staying }: Deletion): string {
  const deleted = [
    ...(projects === 0 ? [] : [
      `${counted(projects, 'project')} with ${counted(files, 'file')} and all their saved versions`,
    ]),
    ...(labs === 0 ? [] : [`${counted(labs, 'lab')}, whose students keep their projects`]),
  ]
  const parts = [
    deleted.length === 0
      ? 'There are no projects to delete.'
      : `This also deletes ${deleted.join(', and ')}.`,
  ]
  if (labStaff.length > 0) {
    parts.push(`${inWords(labStaff)} ${labStaff.length === 1 ? 'runs' : 'run'} some of those ` +
      'labs too, and will not have them any more.')
  }
  if (staying.length > 0) {
    parts.push('What others may edit stays, and goes to the first of them: ' +
      `${inWords(staying.map(({ name, heir }) => `${name} (to ${heir})`))}.`)
  }
  return [...parts, 'It cannot be undone.'].join(' ')
}
