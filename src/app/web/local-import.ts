// Carrying what is stored in this browser into an account, when someone signs in.
//
// Signing in swaps the projects out (see server-session.ts), so work saved in this
// browser before stops being listed. Nothing is destroyed, but "my files are gone" is
// what it looks like. So signing in offers to copy it across, once for each project.
//
// Copying rather than moving: what is in the browser stays where it is. If the account
// turns out to be the wrong one, nothing has been lost.

import type { Backend } from '../../fs/backend'
import { BrowserProjects } from '../../fs/browser-projects'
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

/** A project in this browser, and the files that a copy of it has. */
interface LocalProject {
  entry: ProjectEntry
  fs: FS
  names: string[]
}

/** What was copied, for the message afterwards. */
interface Copied {
  /** The names of the projects that the account has now. */
  projects: string[]
  /** Files that arrived under a new name because the account had that one. */
  renamed: { from: string; to: string }[]
  /** Files that could not be copied, and why. */
  failed: { name: string; reason: string }[]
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
export async function offerLocalProjects(target: Projects, account: string): Promise<boolean> {
  let isWanted = false
  await ifFree('scamper-offering-files', async () => {
    const all = await projectsToSettle()
    const found = all.filter(({ names }) => countOf(names) > 0)
    isWanted = found.length > 0 && (await modalConfirm({
      title: 'Copy your files into your account?',
      message:
        `You have ${describeLocal(found)} saved in this browser from before you signed ` +
        'in. Copy everything into your account, so that you have it on every computer?' +
        '\n\nWhat is in this browser stays where it is.',
      confirmLabel: 'Copy',
      cancelLabel: 'Not now',
    }))
    if (isWanted) {
      const message = describeCopied(await copyInto(target, account, found))
      if (message !== null) await modalAlert(message)
    }
    for (const project of all) {
      // Scratch also if it is empty: what comes later can be someone else's.
      if (project.entry.isScratch || found.includes(project)) await settle(project.entry)
    }
  })
  return isWanted
}

/** @returns the projects in this browser that were not offered yet, if they can be read */
async function projectsToSettle(): Promise<LocalProject[]> {
  const found: LocalProject[] = []
  // There are none where a browser keeps no files.
  for (const entry of await local.list().catch(() => [])) {
    try {
      const opened = (await isSettled(entry)) ? undefined : await local.open(entry.id)
      if (opened === undefined) continue
      found.push({ entry, fs: opened.fs, names: filesToCopy(await opened.fs.getFileList()) })
    } catch (e) {
      // Another visit may be able to.
      console.warn(`Could not read the project ${entry.name}:`, e)
    }
  }
  return found
}

async function isSettled({ id, isScratch }: ProjectEntry): Promise<boolean> {
  return (isScratch
    ? readStoredConfig()?.localFilesOffered
    : (await local.offerOf(id))?.isSettled) ?? false
}

/** Remembers that a project needs no other offer. */
async function settle({ id, isScratch }: ProjectEntry): Promise<void> {
  if (isScratch) {
    writeStoredConfig({ ...(readStoredConfig() ?? firstConfig()), localFilesOffered: true })
  } else {
    await local.setOffer(id, { isSettled: true })
  }
}

async function copyInto(
  target: Projects,
  account: string,
  found: LocalProject[],
): Promise<Copied> {
  const copied: Copied = { projects: [], renamed: [], failed: [] }
  for (const { entry, fs, names } of found) {
    const { name: project, isScratch, isArchived } = entry
    const copy = isScratch
      ? await target.openScratch()
      : await openCopy(target, account, entry)
    const place = isScratch ? '' : `${project}/`
    for (const name of names) {
      try {
        // As bytes, whatever the file is: a picture is not text (#889).
        const to = await saveKeepingBoth(copy.fs, name, await fs.loadBytes(name))
        if (to !== name) copied.renamed.push({ from: place + name, to: place + to })
      } catch (e) {
        if (isUnreachable(e) || isNotSignedIn(e)) throw e
        copied.failed.push({
          name: place + name, reason: e instanceof Error ? e.message : String(e),
        })
      }
    }
    if (isScratch) continue
    if (isArchived && copy.project) await target.setArchived(copy.project.id, true)
    copied.projects.push(project)
    // Now, and not at the end, since a later one can break off.
    await settle(entry)
  }
  return copied
}

/** @returns the copy of a project in `account`, which an earlier try may have begun */
async function openCopy(
  target: Projects,
  account: string,
  { id, name }: ProjectEntry,
): Promise<Backend> {
  const begun = (await local.offerOf(id))?.copy
  const found = begun?.account === account ? await target.open(begun.project) : undefined
  if (found !== undefined) return found

  const project = await target.create(name)
  await local.setOffer(id, { isSettled: false, copy: { account, project } })
  const made = await target.open(project)
  if (made === undefined) throw new Error(`There is no copy of ${name}`)
  return made
}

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

/** @returns what to tell the student, or null if everything is where they see it */
function describeCopied(
  { projects, renamed, failed }: Copied,
): { title: string; message: string } | null {
  const paragraphs: string[] = []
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
      : renamed.length > 0 ? 'Some copies were renamed' : 'Copied your projects',
    message: paragraphs.join('\n\n'),
  }
}
