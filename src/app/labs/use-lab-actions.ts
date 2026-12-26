import { ref, type ShallowRef } from 'vue'

import type { LabEntry } from '../../fs/labs'
import type { ProjectEntry } from '../../fs/projects'
import type { ServerLabs } from '../../fs/server-labs'
import type { ServerProjects } from '../../fs/server-projects'
import { confirmDeletion } from '../shared/confirm-deletion'
import { howLongAgo } from '../shared/how-long-ago'
import type { Account } from '../shared/use-account'
import type { useChanges } from '../shared/use-changes'
import { modalAlert, modalChoice, modalConfirm } from '../web/composables/use-modals'
import type { MenuItem } from '../web/menu'
import { askForLabName } from '../web/project-name'
import { labLink } from '../web/share-link'

const COPIED =
  'Each student starts with a copy of the files in one of your projects, as they are at ' +
  'that moment.'

/**
 * What one can do with labs (#904), and what is asked before that.
 * @param projects those of whoever is signed in, once that is known
 * @param leavePage leaves the page of a lab that is gone, if this is one
 */
export function useLabActions(
  account: Account,
  projects: Readonly<ShallowRef<ServerProjects | null>>,
  { notice, change: changeList, reportChange }: ReturnType<typeof useChanges>,
  leavePage: () => void,
) {
  /** The lab that the dialog is open for that says who else runs it. */
  const staffedLab = ref<LabEntry | null>(null)

  const change = (
    doing: string,
    action: (labs: ServerLabs) => Promise<void>,
    done?: string,
  ) => changeList(doing, async () => {
    if (projects.value !== null) await action(projects.value.labs)
  }, done)

  /**
   * Asks what students start with.
   * @param confirmLabel what is done with it
   * @param now the id of the project that it is, which is the first to choose from
   * @returns the id of a project, null for no files, or undefined if one gave up
   */
  async function askForStarter(message: string, confirmLabel: string, now?: string) {
    let own: ProjectEntry[]
    try {
      own = (await projects.value?.list() ?? [])
        .filter(({ role, isScratch }) => role === 'owner' && !isScratch)
    } catch (e) {
      reportChange('Listing your projects', e)
      return undefined
    }
    const choices = [
      { label: 'No files', value: '' },
      ...own.map(({ id, name, changedAt }) => ({
        // Two can have the same name.
        label: `${name} (changed ${howLongAgo(new Date(changedAt), new Date())})`,
        value: id,
      })),
    ]
    const first = choices.filter(({ value }) => value === now)
    const chosen = await modalChoice({
      title: 'What students start with',
      message,
      confirmLabel,
      choices: [...first, ...choices.filter((choice) => !first.includes(choice))],
    })
    if (chosen === null) return undefined
    return chosen === '' ? null : chosen
  }

  async function create() {
    const name = await askForLabName({
      title: 'New lab',
      message: 'Enter a name for the lab, which is also that of the projects that students start.',
      confirmLabel: 'Next',
    })
    if (name === null) return
    const starter = await askForStarter(COPIED, 'Make Lab')
    if (starter === undefined) return
    await change(
      `Making ${name}`,
      (labs) => labs.create(name, starter),
      `${name} is ready. Copy its link, and send it to your students.`,
    )
  }

  async function rename({ id, name }: LabEntry) {
    const to = await askForLabName({
      title: 'Rename lab',
      message:
        `Enter a new name for ${name}. The projects that students have started already ` +
        'keep theirs.',
      defaultValue: name,
      confirmLabel: 'Rename',
    })
    if (to === null || to === name) return
    await change(`Renaming ${name}`, (labs) => labs.rename(id, to), `${name} is now called ${to}.`)
  }

  async function changeStarter({ id, name, starter: now }: LabEntry) {
    const starter = await askForStarter(
      `${COPIED} Those who have started ${name} already keep what they have.`,
      'Change Starter',
      now === 'gone' ? undefined : now?.id,
    )
    if (starter === undefined) return
    await change(
      `Changing the starter of ${name}`,
      (labs) => labs.setStarter(id, starter),
      `Changed what students start ${name} with.`,
    )
  }

  async function copyLink({ name, link }: LabEntry) {
    if (link === null) return
    // Or it is not read out if it was copied before.
    notice.value = ''
    try {
      await navigator.clipboard.writeText(labLink(link))
      notice.value = `The link of ${name} is copied.`
    } catch {
      await modalAlert({
        title: `The link of ${name}`,
        message: `Your browser did not let Scamper copy it. Here it is:\n\n${labLink(link)}`,
      })
    }
  }

  const renewLink = ({ id, name }: LabEntry) => change(
    `Making a link for ${name}`,
    (labs) => labs.renewLink(id),
    `${name} has a new link. Copy it, and send it to your students.`,
  )

  async function endLink({ id, name }: LabEntry) {
    const isWanted = await modalConfirm({
      title: `End the link of ${name}?`,
      message:
        'Nobody else can start the lab then. Those who have started go on, and can take ' +
        'their projects out of the lab, which you do not see any more after that.\n\n' +
        'You can make a new link later.',
      confirmLabel: 'End Link',
    })
    if (!isWanted) return
    await change(`Ending the link of ${name}`, (labs) => labs.endLink(id),
      `The link of ${name} has ended.`)
  }

  async function remove({ id, name }: LabEntry) {
    const isWanted = await confirmDeletion(
      name,
      'Students keep the projects that they have started, and nobody sees them through the ' +
      'lab any more. It cannot be undone.',
    )
    if (!isWanted) return
    await change(`Deleting ${name}`, async (labs) => {
      await labs.remove(id)
      leavePage()
    }, `Deleted ${name}.`)
  }

  async function leave({ id, name, owner }: LabEntry) {
    const isWanted = await modalConfirm({
      title: `Leave ${name}?`,
      message:
        `You do not see its projects any more then. To run it with ${owner} again, you need ` +
        'them to add you.',
      confirmLabel: 'Leave',
      danger: true,
    })
    if (!isWanted) return
    await change(`Leaving ${name}`, async (labs) => {
      if (account.user !== null) await labs.removeStaff(id, account.user.id)
      leavePage()
    }, `You have left ${name}.`)
  }

  /** @returns what whoever is signed in can do with `lab`, for its menu */
  const menuOf = (lab: LabEntry): MenuItem[] => lab.isOwner
    ? [
        { label: 'Rename…', run: () => rename(lab) },
        { label: 'Change Starter…', run: () => changeStarter(lab) },
        lab.link === null
          ? { label: 'New Link', run: () => renewLink(lab) }
          : { label: 'End Link…', run: () => endLink(lab) },
        { label: 'Instructors…', run: () => { staffedLab.value = lab } },
        { label: 'Delete…', danger: true, run: () => remove(lab) },
      ]
    : [{ label: 'Leave…', danger: true, run: () => leave(lab) }]

  return { staffedLab, create, changeStarter, copyLink, menuOf }
}
