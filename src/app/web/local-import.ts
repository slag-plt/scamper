// Carrying what is stored in this browser into an account, when someone signs in.
//
// Signing in swaps the projects out (see server-session.ts), so work saved in this
// browser before stops being listed. Nothing is destroyed, but "my files are gone" is
// what it looks like. So signing in offers to copy it across, once for each project.
//
// Copying rather than moving: what is in the browser stays where it is. If the account
// turns out to be the wrong one, nothing has been lost.

import type { Backend } from '../../fs/backend'
import { BrowserProjects, type Offer } from '../../fs/browser-projects'
import type { FS } from '../../fs/fs'
import type { ProjectEntry, Projects } from '../../fs/projects'
import { isNotSignedIn } from '../../fs/session'
import { isUnreachable } from '../../fs/unreachable'
import { modalAlert, modalConfirm } from './composables/use-modals'
import { filesToCopy, isFolderFile } from './folders'
import { firstConfig, readStoredConfig, writeStoredConfig } from './ide-config'
import { inWords } from './in-words'
import { saveKeepingBoth } from './keep-both'
import { ifFree } from './locks'

/** What it takes to find out about the offer of a project. */
export type ProjectId = Pick<ProjectEntry, 'id' | 'isScratch'>

/** A project in this browser that is offered. */
interface LocalProject {
  entry: ProjectEntry
  fs: FS
  /** The files that a copy of it has. */
  names: string[]
  /** What became of an earlier offer. If one has a copy begun, that broke off. */
  offer?: Offer
}

/** What became of one of them, for the message afterwards. */
interface Copied {
  project: LocalProject
  /** Whether there is no more to do for it, so that it is not offered again. */
  isOver: boolean
  /** Files that arrived under a new name because the account had that one. */
  renamed: { from: string; to: string }[]
  /** What could not be copied, and why. */
  failed: { name: string; reason: string }[]
}

/** What the page that makes the offer does with it. */
interface Page {
  /** Whether it shows the files of the account's Scratch, so that what arrives is seen. */
  showsScratch: boolean
  /** Called when the copying begins, and when it is over. */
  onCopying?: (isCopying: boolean) => void
}

const local = new BrowserProjects()

/**
 * Offers to copy what is in this browser into an account, unless another tab does, and
 * then copies it. A project that is there only in part, since an earlier try broke off,
 * gets the rest.
 *
 * @param target the projects of the account with the id `account`
 * @returns whether anything was copied
 * @throws if the server cannot be reached or the session has ended, since everything else
 *         would fail as well. The next visit offers what is left.
 */
export async function offerLocalProjects(
  target: Projects,
  account: string,
  page: Page,
): Promise<boolean> {
  let isWanted = false
  await ifFree('scamper-offering-files', async () => {
    const all = await projectsToOffer(account)
    const found = all.filter(({ names }) => countOf(names) > 0)
    isWanted = found.length > 0 && (await modalConfirm({
      title: 'Copy your files into your account?',
      message: describeOffer(found),
      confirmLabel: 'Copy',
      cancelLabel: 'Not now',
    }))
    if (isWanted) {
      await copyAll(target, account, found, page)
    } else {
      // Unless a part of it is in the account, which looks like all of it there.
      for (const project of found) if (project.offer?.copy === undefined) await settle(project)
    }
    // Also if it is empty: what comes later can be someone else's.
    for (const project of all) {
      if (project.entry.isScratch && !found.includes(project)) await settle(project)
    }
  })
  return isWanted
}

/** @returns the projects in this browser to offer to `account`, if they can be read */
async function projectsToOffer(account: string): Promise<LocalProject[]> {
  const found: LocalProject[] = []
  // There are none where a browser keeps no files.
  for (const entry of await local.list().catch(() => [])) {
    try {
      const offer = await offerOf(entry)
      // Whoever has begun to copy it is the one to go on, on a computer that many use.
      const isTheirs = offer?.copy !== undefined && offer.copy.account !== account
      const opened = offer?.isSettled || isTheirs ? undefined : await local.open(entry.id)
      if (opened === undefined) continue
      const names = filesToCopy(await opened.fs.getFileList())
      found.push({ entry, fs: opened.fs, names, offer })
    } catch (e) {
      // Another visit may be able to.
      console.warn(`Could not read the project ${entry.name}:`, e)
    }
  }
  return found
}

/** @returns what became of the offer of a project. That of Scratch is in the config. */
async function offerOf({ id, isScratch }: ProjectId): Promise<Offer | undefined> {
  if (!isScratch) return local.offerOf(id)
  const config = readStoredConfig()
  return config === null
    ? undefined
    : { isSettled: config.localFilesOffered, copy: config.localFilesCopy }
}

/** Has a project offered at the next sign-in, also if that was declined before. */
export async function offerAgain(entry: ProjectId): Promise<void> {
  await setOffer(entry, { ...(await offerOf(entry)), isSettled: false })
}

async function setOffer({ id, isScratch }: ProjectId, offer: Offer): Promise<void> {
  if (!isScratch) return local.setOffer(id, offer)
  writeStoredConfig({
    ...(readStoredConfig() ?? firstConfig()),
    localFilesOffered: offer.isSettled,
    localFilesCopy: offer.copy,
  })
}

/** Remembers that a project needs no other offer. */
async function settle({ entry }: LocalProject): Promise<void> {
  try {
    await setOffer(entry, { isSettled: true })
  } catch (e) {
    // There may be no room. Then it is offered once more.
    console.warn(`Could not remember the offer of ${entry.name}:`, e)
  }
}

// ---------- copying ----------

/** Copies what was offered, and says what became of it. */
async function copyAll(
  target: Projects,
  account: string,
  found: LocalProject[],
  { showsScratch, onCopying }: Page,
): Promise<void> {
  const done: Copied[] = []
  onCopying?.(true)
  window.addEventListener('beforeunload', askToStay)
  try {
    for (const project of found) done.push(await copyProject(target, account, project))
  } finally {
    window.removeEventListener('beforeunload', askToStay)
    onCopying?.(false)
    // Also if this broke off: what is done is not offered again.
    const message = describeCopied(done, showsScratch)
    if (message !== null) await modalAlert(message)
    for (const { project, isOver } of done) if (isOver) await settle(project)
  }
}

const askToStay = (e: BeforeUnloadEvent) => { e.preventDefault() }

/** @throws if there is no use in going on with any other project either */
async function copyProject(
  target: Projects,
  account: string,
  project: LocalProject,
): Promise<Copied> {
  const { entry: { id, name, isScratch, isArchived }, fs, names } = project
  const copied: Copied = { project, isOver: false, renamed: [], failed: [] }
  const fail = (what: string, e: unknown) => {
    if (isUnreachable(e) || isNotSignedIn(e)) throw e
    copied.failed.push({ name: what, reason: e instanceof Error ? e.message : String(e) })
  }

  try {
    // Someone can have deleted it since the question.
    if ((await local.open(id)) === undefined) return copied
    const copy = await openCopy(target, account, project)
    // It has to know them, not to make a file that is called like a folder there.
    await copy.fs.getFileList()
    for (const file of names) {
      const place = isScratch ? '' : `${name}/`
      try {
        // As bytes, whatever the file is: a picture is not text (#889).
        const to = await saveKeepingBoth(copy.fs, file, await fs.loadBytes(file))
        if (to !== file) copied.renamed.push({ from: place + file, to: place + to })
      } catch (e) {
        fail(place + file, e)
      }
    }
    if (isArchived && copy.project) await target.setArchived(copy.project.id, true)
    copied.isOver = true
  } catch (e) {
    fail(isScratch ? 'Your files' : `The project ${name}`, e)
  }
  // Now, since a later one can break off. If there is something to tell, only after that.
  if (copied.isOver && copied.renamed.length + copied.failed.length === 0) await settle(project)
  return copied
}

/** @returns the copy of a project in `account`, which an earlier try may have begun */
async function openCopy(
  target: Projects,
  account: string,
  { entry, offer }: LocalProject,
): Promise<Backend> {
  const found = entry.isScratch
    ? await target.openScratch()
    : offer?.copy && (await target.open(offer.copy.project))
  const project = found?.project?.id ?? (await target.create(entry.name))
  try {
    await setOffer(entry, { isSettled: false, copy: { account, project } })
  } catch (e) {
    // Without that, each visit would make another one.
    if (found === undefined) await target.remove(project)
    throw e
  }
  const copy = found ?? (await target.open(project))
  if (copy === undefined) throw new Error(`There is no copy of ${entry.name}`)
  return copy
}

// ---------- what to say ----------

/** @returns how many of `names` are files to a student, unlike what keeps a folder */
function countOf(names: readonly string[]): number {
  return names.filter((name) => !isFolderFile(name)).length
}

/** @returns what there is, as in "2 files and the project lab 3" */
function describeLocal(found: LocalProject[]): string {
  const files = countOf(found.find(({ entry }) => entry.isScratch)?.names ?? [])
  const projects = found.filter(({ entry }) => !entry.isScratch).map(({ entry }) => entry.name)
  return [
    ...(files === 0 ? [] : [files === 1 ? '1 file' : `${files.toString()} files`]),
    ...(projects.length === 0 ? [] : [describeProjects(projects)]),
  ].join(' and ')
}

function describeProjects(names: string[]): string {
  return `the project${names.length === 1 ? '' : 's'} ${inWords(names)}`
}

function describeOffer(found: LocalProject[]): string {
  const begun = found.filter(({ offer }) => offer?.copy !== undefined)
    .map(({ entry }) => (entry.isScratch ? 'your files' : entry.name))
  return [
    ...(begun.length === 0 ? [] : [
      `Copying ${inWords(begun)} broke off the last time, so your account may have only a part.`,
    ]),
    `You have ${describeLocal(found)} saved in this browser from before you signed in. ` +
      'Copy everything into your account, so that you have it on every computer?',
    'What is in this browser stays where it is. Earlier versions of your files are only here.',
  ].join('\n\n')
}

/** @returns what to tell the student, or null if everything is where they see it */
function describeCopied(
  done: Copied[],
  showsScratch: boolean,
): { title: string; message: string } | null {
  const over = done.filter(({ isOver }) => isOver).map(({ project }) => project)
  const projects = over.filter(({ entry }) => !entry.isScratch).map(({ entry }) => entry.name)
  const renamed = done.flatMap((copied) => copied.renamed)
  const failed = done.flatMap((copied) => copied.failed)
  const paragraphs: string[] = []
  if (!showsScratch && over.some(({ entry }) => entry.isScratch)) {
    paragraphs.push('Your files are in your project Scratch now.')
  }
  if (projects.length > 0) {
    paragraphs.push(`Your account has ${describeProjects(projects)} now, under Projects.`)
  }
  if (renamed.length > 0) {
    paragraphs.push(
      'Your account already had these names, so the copies came in as:',
      renamed.map(({ from, to }) => `${from} -> ${to}`).join('\n'),
    )
  }
  if (failed.length > 0) {
    paragraphs.push(
      'These could not be copied. They are still in this browser, where you can ' +
        'see them by signing out:',
      failed.map(({ name, reason }) => `${name}: ${reason}`).join('\n'),
    )
  }
  if (paragraphs.length === 0) return null
  return {
    title: failed.length > 0
      ? 'Some files were not copied'
      : renamed.length > 0 ? 'Some copies were renamed' : 'Copied your files',
    message: paragraphs.join('\n\n'),
  }
}
