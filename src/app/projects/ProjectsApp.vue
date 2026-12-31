<script setup lang="ts">
import { computed, onMounted, onUnmounted, ref, shallowRef, watch } from 'vue'

import type { Projects } from '../../fs'
import { setAccount } from '../../fs/account'
import { BrowserProjects } from '../../fs/browser-projects'
import type { LabInvitation } from '../../fs/labs'
import { NoStorageError } from '../../fs/opfs'
import type { JoinedProject, ProjectEntry, ProjectInvitation } from '../../fs/projects'
import { ServerProjects } from '../../fs/server-projects'
import { isNotSignedIn } from '../../fs/session'
import { isUnreachable } from '../../fs/unreachable'
import { confirmDeletion } from '../shared/confirm-deletion'
import PageHeader from '../shared/PageHeader.vue'
import { useAccount } from '../shared/use-account'
import { useChanges } from '../shared/use-changes'
import { messageOf, useFresh } from '../shared/use-fresh'
import { useRowMenu } from '../shared/use-row-menu'
import ModalHost from '../web/components/ModalHost.vue'
import PopupMenu from '../web/components/PopupMenu.vue'
import ShareDialog from '../web/components/ShareDialog.vue'
import { modalConfirm } from '../web/composables/use-modals'
import { filesToCopy } from '../web/folders'
import { inWords } from '../web/in-words'
import { offerLocalProjects } from '../web/local-import'
import type { MenuItem } from '../web/menu'
import { ideWith, isForAccount, leaveFor, missingProject } from '../web/page-project'
import { askForProjectName, NEW_PROJECT_PROMPT } from '../web/project-name'
import { isInBrowser, serverProjects, serverSession } from '../web/server-session'
import { dropLinkInAddress, labLinkInAddress, linkInAddress } from '../web/share-link'
import { acquireLock, releaseLock } from '../web/single-instance'
import { Turns } from '../web/turns'
import JoinProject from './JoinProject.vue'
import LabStart from './LabStart.vue'
import ProjectTable from './ProjectTable.vue'
import YourAccount from './YourAccount.vue'
import { listed } from './project-list'

/*
 * The list of projects (#903): of an account for whoever is signed in, and otherwise of
 * this browser. The IDE shows one of them at a time, and each name here leads there. Below
 * them is that account itself (#920).
 */

const turns = new Turns()
const account = useAccount(turns)

/** Where the projects are, once that is known. */
const projects = shallowRef<Projects | null>(null)
const isOnServer = ref(false)

const entries = ref<ProjectEntry[] | null>(null)
/** When they were listed. */
const now = ref(new Date())

const search = ref('')
const showsArchived = ref(false)
const found = computed(() => listed(entries.value ?? [], search.value))

/** The project that the IDE was opened for, if that is why it came here. */
const missing = missingProject()
/** Whether it is in this browser, and so not for whoever is signed in. */
const isMissingHere = ref(false)

/** The link that someone sent to share a project, if this page was opened by one. */
const link = linkInAddress()
/** What it leads to, if that is not one's own already. */
const invitation = ref<ProjectInvitation | null>(null)
/** Whether it leads nowhere. */
const isLinkDead = ref(false)
/** Why it could not be followed, if the server said so. */
const linkError = ref<string | null>(null)
/** The project that it led to, if there is something to say about one's own of its lab. */
const joined = ref<JoinedProject | null>(null)
/** Whether this page is left for it. */
let isLeaving = false
let hasAskedToSignIn = false

/** The link of a lab (#904), if this page was opened by one, and what it leads to. */
const linkToLab = labLinkInAddress()
const lab = ref<LabInvitation | null>(null)
/** Why it could not be followed, if the server said so. */
const labError = ref<string | null>(null)

/** Whether whoever is signed in is an instructor, once that is known. */
const isInstructor = ref<boolean | null>(null)

// ---------- the list ----------

/** Whether there can be projects in this browser, once that is known. */
const canUseBrowser = ref(false)
void isInBrowser(null).then((can) => { canUseBrowser.value = can })

/** @returns whether `e` is about a browser that keeps no files, and not only for a moment */
const hasNoStorage = (e: unknown): e is NoStorageError =>
  e instanceof NoStorageError && entries.value === null

const { isAway, error, refresh, attempt } = useFresh(account, async () => {
  if (projects.value === null) await find()
  void askWhetherInstructor()
  if (await followLink()) return
  await askAboutLab()
  if (isForAccount()) askToSignIn('Sign in to see your account.')
  await list().catch((e: unknown) => {
    if (hasNoStorage(e)) {
      console.warn(e)
      // Those of an account are still within reach.
      askToSignIn('Sign in to work with the projects in your account.')
    }
    throw e
  })
  void offerOnce()
}, (e) => {
  if (hasNoStorage(e)) return e.message
  const reason = messageOf(e instanceof NoStorageError ? e.cause : e)
  return `Scamper cannot list your projects. (${reason})`
})

async function find() {
  const onServer = await serverProjects()
  // Someone may have chosen those in this browser meanwhile.
  if (projects.value !== null) return
  account.session = serverSession()
  projects.value = onServer ?? new BrowserProjects()
  isOnServer.value = onServer !== undefined
}

/** Finds out, once, whether to lead to the labs. The page can do without. */
async function askWhetherInstructor() {
  const all = projects.value
  if (isInstructor.value !== null || !(all instanceof ServerProjects)) return
  isInstructor.value = await all.labs.list().then((labs) => labs.isInstructor, () => null)
}

/** @returns whether the link of this page still has to be followed */
const mayFollow = () => !isLeaving && !isLinkDead.value && joined.value === null

/**
 * Asks what this page's address leads to, if it is a link to a project, and opens that if
 * whoever is signed in has it already. Whoever is not signed in is asked to do that first,
 * which loads this page again.
 * @returns whether this page is left for the project
 */
async function followLink(): Promise<boolean> {
  if (link === null || !mayFollow()) return isLeaving
  const all = projects.value
  if (!(all instanceof ServerProjects)) {
    askToSignIn('Sign in to open the project that is shared with you.')
    return false
  }
  try {
    const found = await all.invitation(link)
    linkError.value = null
    // As in `find`, and they can have joined meanwhile.
    if (!mayFollow() || projects.value !== all) return isLeaving
    if (found?.isTheirs) return await join(all, link)
    invitation.value = found ?? null
    if (found === undefined) endLink()
  } catch (e) {
    // The list has the same trouble then, and says so.
    if (isUnreachable(e) || isNotSignedIn(e)) throw e
    linkError.value = messageOf(e)
  }
  return false
}

/**
 * Joins the project that a link leads to, and opens it unless there is something to say.
 * @returns whether this page is left for it
 */
async function join(all: ServerProjects, by: string): Promise<boolean> {
  const found = await all.join(by)
  if (found !== undefined && found.replaced === undefined && found.own === undefined) {
    isLeaving = true
    leaveFor(ideWith(found.id), 'replace')
    return true
  }
  invitation.value = null
  if (found === undefined) {
    endLink()
  } else {
    joined.value = found
    dropLinkInAddress()
  }
  return false
}

/** Says that the link leads nowhere, and does not follow it again. */
function endLink() {
  isLinkDead.value = true
  dropLinkInAddress()
}

/** Asks what the link of a lab leads to, if this page's address is one. */
async function askAboutLab() {
  if (linkToLab === null) return
  const all = projects.value
  if (!(all instanceof ServerProjects)) {
    askToSignIn('Sign in to start the lab.')
    return
  }
  try {
    const found = await all.labs.invitation(linkToLab)
    // As in `find`.
    if (projects.value !== all) return
    lab.value = found ?? null
    labError.value = null
  } catch (e) {
    if (isUnreachable(e) || isNotSignedIn(e)) throw e
    labError.value = messageOf(e)
  }
}

/** Asks whoever cannot get further without it to sign in, once. */
function askToSignIn(why: string) {
  if (!account.canSignIn || hasAskedToSignIn) return
  hasAskedToSignIn = true
  account.askToSignIn(why)
}

async function list() {
  const from = projects.value
  const all = await from?.list() ?? null
  const isFound = missing !== null && (await from?.find(missing)) !== undefined
  // As in `find`.
  if (projects.value !== from) return
  if (missing !== null) {
    // Whoever has signed in meanwhile can have it.
    if (isFound) {
      leaveFor(ideWith(missing), 'replace')
      return
    }
    isMissingHere.value = isOnServer.value && (await isInBrowser(missing))
  }
  entries.value = all
  now.value = new Date()
}

let hasOffered = false

/** Offers whoever is signed in to copy what is in this browser, as the IDE does. */
async function offerOnce() {
  const { value: all } = projects
  if (hasOffered || all === null || account.user === null) return
  hasOffered = true
  const { id } = account.user
  const isCopied = await turns.take(async () => {
    try {
      return await offerLocalProjects(all, id, {
        showsScratch: false,
        onCopying: (isCopying) => { notice.value = isCopying ? 'Copying your files…' : '' },
      })
    } catch (e) {
      reportChange('Copying your files', e)
      // Some of it can be there.
      return true
    }
  })
  if (isCopied) await refresh()
}

/** Goes on as if nobody was signed in, while the server does not answer. */
async function useBrowser() {
  // The page says how to sign in for a link. Nobody who chose this wants to be asked.
  hasAskedToSignIn = true
  setAccount(null)
  if (account.session !== null) account.session = { ...account.session, user: null }
  invitation.value = null
  lab.value = null
  labError.value = null
  isOnServer.value = false
  projects.value = new BrowserProjects()
  await attempt(list)
}

// ---------- what one can do ----------

const newButton = ref<HTMLButtonElement | null>(null)
const { notice, change: changeList, reportChange } =
  useChanges(account, turns, refresh, () => newButton.value)

/** Waits until it is known where the projects are, as one can ask for a new one before. */
async function whereTheyAre(): Promise<Projects> {
  while (projects.value === null) {
    await new Promise((resolve) => { watch(projects, resolve, { once: true }) })
  }
  return projects.value
}

/**
 * Does something to the projects, and lists them again.
 * @param doing what that is, as in "Deleting lab 3"
 * @param done what to say afterwards
 */
async function change(
  doing: string,
  action: (projects: Projects) => Promise<void>,
  done = '',
) {
  await changeList(doing, async () => {
    const all = await whereTheyAre()
    try {
      // A tab with the IDE could write back what is changed here. On the server, that
      // settles what several pages do.
      if (!isOnServer.value && !(await acquireLock())) {
        throw new Error(
          'Scamper is open in another tab. Please close it there first, and then try again.')
      }
      await action(all)
    } finally {
      releaseLock()
    }
  }, done)
}

/** Leaves this page for the project `id`, but not while files are copied, as by the offer. */
async function openProject(id: string) {
  await turns.idle()
  leaveFor(ideWith(id))
}

async function handleNew() {
  const name = await askForProjectName(NEW_PROJECT_PROMPT)
  if (name === null) return
  let id: string | undefined
  await change(`Creating ${name}`, async (all) => { id = await all.create(name) })
  if (id !== undefined) await openProject(id)
}

async function handleJoin() {
  if (link === null || invitation.value === null) return
  await change(`Joining ${invitation.value.name}`, async (all) => {
    // Not again for a second click, which has waited for the first.
    if (all instanceof ServerProjects && invitation.value !== null && !isLeaving) {
      await join(all, link)
    }
  })
}

async function handleStart() {
  if (linkToLab === null || lab.value === null) return
  let id: string | undefined
  await change(`Starting ${lab.value.name}`, async (all) => {
    if (all instanceof ServerProjects) id = await all.labs.start(linkToLab)
  })
  if (id !== undefined) await openProject(id)
}

async function handleRename({ id, name }: ProjectEntry) {
  const to = await askForProjectName({
    title: 'Rename project',
    message: `Enter a new name for ${name}`,
    defaultValue: name,
    confirmLabel: 'Rename',
  })
  if (to === null || to === name) return
  await change(`Renaming ${name}`, (all) => all.rename(id, to), `${name} is now called ${to}.`)
}

async function handleCopy({ id, name }: ProjectEntry) {
  const to = await askForProjectName({
    title: 'Copy project',
    message: `Enter a name for the copy of ${name}. It has the same files, without their ` +
      'earlier versions, and is only yours.',
    defaultValue: `${name} copy`,
    confirmLabel: 'Copy',
  })
  if (to === null) return
  await change(`Copying ${name}`, async (all) => {
    const opened = await all.open(id)
    if (opened === undefined) throw new Error('You do not have this project any more.')
    const names = filesToCopy(await opened.fs.getFileList())
    await all.create(to, { project: id, folder: '', names })
  }, `Copied ${name} to ${to}.`)
}

async function handleArchive({ id, name, isArchived }: ProjectEntry) {
  await change(
    isArchived ? `Unarchiving ${name}` : `Archiving ${name}`,
    (all) => all.setArchived(id, !isArchived),
    isArchived
      ? `${name} is in the list again.`
      : `${name} is archived. It is at the end of the list, under “Show archived”.`,
  )
}

async function handleTakeOut({ id, name, others, lab: from }: ProjectEntry) {
  if (from === undefined) return
  const isWanted = await modalConfirm({
    title: `Take ${name} out of the lab?`,
    message:
      `The instructors of ${from.name} do not see it any more. The project stays as it is` +
      (others.length > 0 ? `, for ${inWords(others)} too.` : '.') +
      ' You cannot put it back.',
    confirmLabel: 'Take It Out',
  })
  if (!isWanted) return
  await change(`Taking ${name} out of the lab`, async (all) => {
    if (all instanceof ServerProjects) await all.takeOut(id)
  }, `${name} is not in the lab any more.`)
}

/** What can be done to a project that is one's own, and in a lab. */
const takeOutItem = (project: ProjectEntry): MenuItem => {
  const hasLink = project.lab?.hasLink === true
  return {
    label: hasLink
      ? 'Take It Out of the Lab (once the lab\'s link has ended)'
      : 'Take It Out of the Lab…',
    disabled: hasLink,
    run: () => handleTakeOut(project),
  }
}

/** One's own project of the lab that a partner's is in too, after joining that one. */
const ownBesides = computed(() =>
  entries.value?.find(({ id }) => id === joined.value?.own?.id) ?? null)
const joinedEntry = computed(() =>
  entries.value?.find(({ id }) => id === joined.value?.id) ?? null)

/** The id of the project that the dialog is open for that says who has it. */
const sharingId = ref<string | null>(null)
const sharing = computed(() =>
  entries.value?.find(({ id }) => id === sharingId.value) ?? null)

async function handleLeave({ id, name, owner, role }: ProjectEntry) {
  const isWanted = await modalConfirm({
    title: `Leave ${name}?`,
    message: role === 'instructor'
      ? `It goes from your list, and ${owner} keeps it. You still see it in your lab.`
      : `It goes from your list, and ${owner} keeps it. To have it again, you need a link ` +
        'from them. If you want to keep the files, make a copy first.',
    confirmLabel: 'Leave',
    danger: true,
  })
  if (!isWanted) return
  await change(`Leaving ${name}`, async (all) => {
    if (all instanceof ServerProjects) await all.leave(id)
  }, `You have left ${name}.`)
}

async function handleDelete(project: ProjectEntry) {
  const { id, name, others } = project
  if (others.length > 0) {
    const isWanted = await modalConfirm({
      title: `Others have ${name}`,
      message:
        `${inWords(others)} would lose this project as well. Stop sharing it before you ` +
        'delete it.',
      confirmLabel: 'Stop Sharing…',
    })
    if (isWanted) sharingId.value = id
    return
  }
  const isWanted = await confirmDeletion(
    name,
    'This deletes the project with all its files and their earlier versions. It cannot be ' +
    'undone.',
  )
  if (!isWanted) return
  await change(`Deleting ${name}`, (all) => all.remove(id), `Deleted ${name}.`)
}

// ---------- the menu of a project ----------

const { menuFor, menuPos, toggleMenu } = useRowMenu<ProjectEntry>()

const menuItems = computed<MenuItem[]>(() => {
  const project = menuFor.value
  if (project === null) return []
  const { role, isArchived } = project
  const forOwner = (item: MenuItem) => (role === 'owner' ? [item] : [])
  const copy = { label: 'Make a Copy…', run: () => handleCopy(project) }
  // Which takes an account.
  const share = account.user !== null
    ? forOwner({ label: 'Share…', run: () => { sharingId.value = project.id } })
    : []
  const takeOut = project.lab === undefined ? [] : forOwner(takeOutItem(project))
  const leave = role === 'owner'
    ? []
    : [{ label: 'Leave…', danger: true, run: () => handleLeave(project) }]
  return isArchived
    ? [
        { label: 'Unarchive', run: () => handleArchive(project) },
        copy,
        ...share,
        ...takeOut,
        ...forOwner({ label: 'Delete…', danger: true, run: () => handleDelete(project) }),
        ...leave,
      ]
    : [
        ...share,
        ...forOwner({ label: 'Rename…', run: () => handleRename(project) }),
        copy,
        ...takeOut,
        { label: 'Archive', run: () => handleArchive(project) },
        ...leave,
      ]
})

// ---------- the page ----------

/** Asks before a change in this browser breaks off. The server completes its own. */
const onBeforeUnload = (e: BeforeUnloadEvent) => {
  if (!isOnServer.value && turns.areTaken()) e.preventDefault()
}

onMounted(() => { window.addEventListener('beforeunload', onBeforeUnload) })
onUnmounted(() => { window.removeEventListener('beforeunload', onBeforeUnload) })
</script>

<template>
  <div class="projects-root">
    <PageHeader page="Projects" :has-labs="isInstructor === true" :account="account" />

    <main class="content">
      <div class="title-row">
        <h1>Projects</h1>
        <input
          v-model="search"
          type="search"
          class="search"
          placeholder="Search projects…"
          aria-label="Search projects"
        />
        <button ref="newButton" type="button" class="new" @click="handleNew">
          New Project…
        </button>
      </div>

      <LabStart v-if="lab !== null" :lab="lab" :is-away="isAway" @start="handleStart" />
      <p v-else-if="linkToLab !== null && (entries ?? error) !== null" class="banner" role="alert">
        <template v-if="labError !== null">
          Scamper could not open the lab. ({{ labError }}) Load this page again to try once
          more.
        </template>
        <template v-else-if="isOnServer">
          This link does not lead to a lab any more. If you started the lab, your project is in
          the list below. Otherwise, ask your instructor for a new link.
        </template>
        <template v-else-if="account.canSignIn">
          This is a link to a lab.
          <button type="button" class="link" @click="account.askToSignIn()">Sign in</button>
          to start it.
        </template>
        <template v-else>
          This is a link to a lab, but Scamper cannot reach a server that has it. Load this
          page again to try once more.
        </template>
      </p>
      <div v-if="joined !== null && joinedEntry !== null" class="banner joined" role="alert">
        <p>
          You have {{ joinedEntry.name }} from {{ joinedEntry.owner }} now.
          <a :href="ideWith(joined.id)">Open it</a>
        </p>
        <p v-if="joined.replaced !== undefined">
          Your own copy of {{ joined.replaced }} had no changes and was removed.
        </p>
        <p v-else-if="ownBesides !== null">
          You also have your own {{ ownBesides.name }}. It was changed or shared, so it stays in
          your list<template v-if="ownBesides.lab">, and in the lab</template>.
          <a :href="ideWith(ownBesides.id)">Open yours</a>
          <template v-if="ownBesides.lab?.hasLink">
            You can take it out of the lab once the lab's link has ended.
          </template>
          <button
            v-else-if="ownBesides.lab"
            type="button"
            class="link"
            @click="handleTakeOut(ownBesides)"
          >Take it out of the lab</button>
        </p>
      </div>
      <JoinProject
        v-if="invitation !== null"
        :project="invitation"
        :is-away="isAway"
        @join="handleJoin"
      />
      <p
        v-else-if="link !== null && joined === null && (entries ?? error) !== null"
        class="banner"
        role="alert"
      >
        <template v-if="isLinkDead">
          This link does not lead to a project any more. Ask whoever sent it for a new one.
        </template>
        <template v-else-if="linkError !== null">
          Scamper could not open the project that is shared with you. ({{ linkError }}) Load
          this page again to try once more.
        </template>
        <template v-else-if="account.canSignIn">
          Someone shares a project with you.
          <button type="button" class="link" @click="account.askToSignIn()">Sign in</button>
          to open it.
        </template>
        <template v-else>
          Someone shares a project with you, but Scamper cannot reach the server that has it.
          Load this page again to try once more.
        </template>
      </p>
      <p v-if="missing !== null && (entries ?? error) !== null" class="banner" role="alert">
        <template v-if="isMissingHere">
          The project that you wanted to open is in this browser, and not in your account.
          Sign out to open it.
        </template>
        <template v-else>
          The project that you wanted to open is not here.
          <template v-if="isOnServer">
            It may have been deleted, or be in another account. If it is someone else's,
            they can send you a link to it.
          </template>
          <template v-else-if="account.canSignIn">
            If it is in your account,
            <button type="button" class="link" @click="account.askToSignIn()">sign in</button>
            to open it.
          </template>
          <template v-else>It may have been deleted, or be on another computer.</template>
        </template>
      </p>
      <p v-if="error !== null" class="banner banner--error" role="alert">{{ error }}</p>
      <p v-if="isAway" class="banner" role="alert">
        The server does not answer at the moment. Scamper keeps trying.
        <template v-if="entries === null && canUseBrowser">
          <button type="button" class="link" @click="useBrowser">
            Show the projects in this browser instead
          </button>
        </template>
      </p>
      <p :class="{ banner: notice !== '' }" role="status">{{ notice }}</p>

      <template v-if="entries !== null">
        <p v-if="!isOnServer" class="aside">
          These projects are in this browser only.
          <template v-if="account.canSignIn && (missing ?? link ?? linkToLab) === null">Sign in for those in your account.</template>
        </p>
        <ProjectTable
          v-if="found.shown.length > 0"
          :projects="found.shown"
          :shows-who="isOnServer"
          :now="now"
          :menu-for="menuFor?.id"
          @menu="toggleMenu"
        />
        <p v-else-if="found.archived.length === 0" class="aside">No projects match.</p>

        <template v-if="found.archived.length > 0">
          <button
            type="button"
            class="link show-archived"
            :aria-expanded="showsArchived"
            @click="showsArchived = !showsArchived"
          >
            {{ showsArchived ? 'Hide' : 'Show' }} archived ({{ found.archived.length }})
          </button>
          <ProjectTable
            v-if="showsArchived"
            aria-label="Archived projects"
            :projects="found.archived"
            :shows-who="isOnServer"
            :now="now"
            :menu-for="menuFor?.id"
            @menu="toggleMenu"
          />
        </template>
      </template>
      <p v-else-if="!isAway && error === null" class="aside">Loading…</p>

      <!-- Not before the list, which would move it. -->
      <YourAccount
        v-if="(entries ?? error) !== null && account.user !== null"
        :user="account.user"
        :account="account"
        :change="changeList"
      />
    </main>

    <PopupMenu
      v-if="menuFor !== null"
      :x="menuPos.x"
      :y="menuPos.y"
      :items="menuItems"
      @close="menuFor = null"
    />
    <ShareDialog
      v-if="sharing !== null && projects instanceof ServerProjects"
      :project="sharing"
      :projects="projects"
      :on-change="refresh"
      :on-problem="(e) => { reportChange('Sharing the project', e) }"
      @close="sharingId = null"
    />
    <ModalHost />
  </div>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped>
.search {
  width: 14rem;
  padding: var(--space-sm) var(--space-md);
  font: inherit;
  color: var(--fg);
  background: var(--surface);
  border: 1px solid var(--border);
  border-radius: var(--radius-md);
}

.joined p {
  margin: 0;
}

.show-archived {
  margin-block: var(--space-xl) var(--space-md);
}
</style>
