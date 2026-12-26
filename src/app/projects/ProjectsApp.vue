<script setup lang="ts">
import { computed, nextTick, onMounted, onUnmounted, ref, shallowRef } from 'vue'

import type { Projects } from '../../fs'
import { setAccount } from '../../fs/account'
import { BrowserProjects } from '../../fs/browser-projects'
import type { LabInvitation } from '../../fs/labs'
import type { JoinedProject, ProjectEntry } from '../../fs/projects'
import { ServerProjects } from '../../fs/server-projects'
import { isNotSignedIn } from '../../fs/session'
import { isUnreachable } from '../../fs/unreachable'
import ThemeToggle from '../shared/ThemeToggle.vue'
import { announceAccountChange, onAccountChange } from '../web/account-change'
import { signInWithPassword, signOut } from '../web/auth-client'
import ModalHost from '../web/components/ModalHost.vue'
import PopupMenu from '../web/components/PopupMenu.vue'
import ShareDialog from '../web/components/ShareDialog.vue'
import SignInModal from '../web/components/SignInModal.vue'
import {
  allModalsAnswered,
  modalAlert,
  modalConfirm,
  modalPrompt,
} from '../web/composables/use-modals'
import { filesToCopy } from '../web/folders'
import { inWords } from '../web/in-words'
import { offerLocalProjects } from '../web/local-import'
import type { MenuItem } from '../web/menu'
import { ideWith, leaveFor, missingProject, PROJECTS_PAGE } from '../web/page-project'
import { askForProjectName, NEW_PROJECT_PROMPT } from '../web/project-name'
import {
  isInBrowser,
  restart,
  serverProjects,
  serverSession,
  type ServerSession,
} from '../web/server-session'
import { dropLinkInAddress, labLinkInAddress, linkInAddress } from '../web/share-link'
import { maySignOut } from '../web/signing-out'
import { acquireLock, releaseLock } from '../web/single-instance'
import { oneAtATime, Turns } from '../web/turns'
import { UnsavedEdits } from '../web/unsaved-edits'
import LabStart from './LabStart.vue'
import ProjectTable from './ProjectTable.vue'
import { listed } from './project-list'

/*
 * The list of projects (#903): of an account for whoever is signed in, and otherwise of
 * this browser. The IDE shows one of them at a time, and each name here leads there.
 */

const appVersion = APP_VERSION

/** How long to wait before asking a server again that did not answer. */
const RETRY_MS = 3000

/** Where the projects are, once that is known. */
const projects = shallowRef<Projects | null>(null)
const isOnServer = ref(false)
const session = shallowRef<ServerSession | null>(null)

const entries = ref<ProjectEntry[] | null>(null)
/** When they were listed. */
const now = ref(new Date())
const isAway = ref(false)
const error = ref<string | null>(null)
/** What was done last, which a screen reader reads out. */
const notice = ref('')

const search = ref('')
const showsArchived = ref(false)
const found = computed(() => listed(entries.value ?? [], search.value))

/** The project that the IDE was opened for, if that is why it came here. */
const missing = missingProject()
/** Whether it is in this browser, and so not for whoever is signed in. */
const isMissingHere = ref(false)

/** The link that someone sent to share a project, if this page was opened by one. */
const link = linkInAddress()
/** Whether it leads nowhere. */
const isLinkDead = ref(false)
/** Why it could not be followed, if the server said so. */
const linkError = ref<string | null>(null)
/** The project that it led to, if there is something to say about one's own of its lab. */
const joined = ref<JoinedProject | null>(null)
let hasAskedToSignIn = false

/** The link of a lab (#904), if this page was opened by one, and what it leads to. */
const linkToLab = labLinkInAddress()
const lab = ref<LabInvitation | null>(null)
/** Why it could not be followed, if the server said so. */
const labError = ref<string | null>(null)

const user = computed(() => session.value?.user ?? null)
const canSignIn = computed(() =>
  user.value === null && session.value?.methods.password === true)

// ---------- the list ----------

/** Lists the projects again. While the server does not answer, it keeps trying. */
const refresh = oneAtATime(async () => {
  try {
    if (projects.value === null) await find()
    if (await followLink()) return
    await askAboutLab()
    await list()
    void offerOnce()
  } catch (e) {
    reportList(e)
  }
})
let retry: ReturnType<typeof setTimeout> | undefined

async function find() {
  const onServer = await serverProjects()
  // Someone may have chosen those in this browser meanwhile.
  if (projects.value !== null) return
  session.value = serverSession()
  projects.value = onServer ?? new BrowserProjects()
  isOnServer.value = onServer !== undefined
}

/**
 * Opens the project that this page's address is a link to, if it is one. Whoever is not
 * signed in is asked to do that first, which loads this page again.
 * @returns whether this page is left for that
 */
async function followLink(): Promise<boolean> {
  if (link === null || isLinkDead.value || joined.value !== null) return false
  if (!(projects.value instanceof ServerProjects)) {
    askToSignIn('Sign in to open the project that is shared with you.')
    return false
  }
  let found: JoinedProject | undefined
  try {
    found = await projects.value.join(link)
  } catch (e) {
    // The list has the same trouble then, and says so.
    if (isUnreachable(e) || isNotSignedIn(e)) throw e
    linkError.value = messageOf(e)
    return false
  }
  if (found !== undefined && found.replaced === undefined && found.own === undefined) {
    leaveFor(ideWith(found.id), 'replace')
    return true
  }
  if (found === undefined) isLinkDead.value = true
  else joined.value = found
  dropLinkInAddress()
  return false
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

/** Asks whoever came by a link to sign in, once. */
function askToSignIn(why: string) {
  if (!canSignIn.value || hasAskedToSignIn) return
  hasAskedToSignIn = true
  openSignIn()
  signInError.value = why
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
  isAway.value = false
  error.value = null
}

let hasOffered = false

/** Offers whoever is signed in to copy what is in this browser, as the IDE does. */
async function offerOnce() {
  const { value: all } = projects
  if (hasOffered || all === null || user.value === null) return
  hasOffered = true
  const { id } = user.value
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
  clearTimeout(retry)
  // The page says how to sign in for a link. Nobody who chose this wants to be asked.
  hasAskedToSignIn = true
  setAccount(null)
  if (session.value !== null) session.value = { ...session.value, user: null }
  lab.value = null
  labError.value = null
  isOnServer.value = false
  projects.value = new BrowserProjects()
  await list().catch(reportList)
}

/** Says why there is no list, or none that is up to date. */
function reportList(e: unknown) {
  clearTimeout(retry)
  isAway.value = isUnreachable(e)
  if (isAway.value) retry = setTimeout(() => { void refresh() }, RETRY_MS)
  else if (isNotSignedIn(e)) askToSignInAgain()
  else {
    // Unless they were listed before.
    const hasNoStorage = !isOnServer.value && entries.value === null
    error.value = hasNoStorage
      ? `Scamper cannot keep projects in this browser, as in some private windows. (${messageOf(e)})`
      : `Scamper cannot list your projects. (${messageOf(e)})`
  }
}

const messageOf = (e: unknown) => (e instanceof Error ? e.message : String(e))

// ---------- what one can do ----------

/** One after the other, since copying many files can take a while. */
const turns = new Turns()
const newButton = ref<HTMLButtonElement | null>(null)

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
  const all = projects.value
  if (all === null) return
  await turns.take(async () => {
    notice.value = `${doing}…`
    try {
      // A tab with the IDE could write back what is changed here. On the server, that
      // settles what several pages do.
      if (!isOnServer.value && !(await acquireLock())) {
        throw new Error(
          'Scamper is open in another tab. Please close it there first, and then try again.')
      }
      await action(all)
      notice.value = done
    } catch (e) {
      notice.value = ''
      reportChange(doing, e)
    } finally {
      releaseLock()
    }
  })
  await refresh()
  await keepFocus()
}

/** Says why `doing` something did not work. */
function reportChange(doing: string, e: unknown) {
  if (isNotSignedIn(e)) askToSignInAgain()
  else void modalAlert({ title: `${doing} did not work`, message: messageOf(e) })
}

/** Puts the focus on a button that stays, if it was in a row that has gone (#898). */
async function keepFocus() {
  // A message gives it back when it closes, but not to a row that is gone.
  await allModalsAnswered()
  await nextTick()
  if (document.activeElement === document.body) newButton.value?.focus()
}

async function handleNew() {
  const name = await askForProjectName(NEW_PROJECT_PROMPT)
  if (name === null) return
  let id: string | undefined
  await change(`Creating ${name}`, async (all) => { id = await all.create(name) })
  if (id !== undefined) leaveFor(ideWith(id))
}

async function handleStart() {
  if (linkToLab === null || lab.value === null) return
  let id: string | undefined
  await change(`Starting ${lab.value.name}`, async (all) => {
    if (all instanceof ServerProjects) id = await all.labs.start(linkToLab)
  })
  if (id !== undefined) leaveFor(ideWith(id))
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
      : `${name} is archived. It is at the end of this page, under “Show archived”.`,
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
  const typed = await modalPrompt({
    title: `Delete ${name} for good?`,
    message:
      'This deletes the project with all its files and their earlier versions. It cannot ' +
      `be undone.\n\nTo go ahead, type its name: ${name}`,
    confirmLabel: 'Delete for Good',
    danger: true,
  })
  if (typed === null) return
  if (typed.trim() !== name.trim()) {
    await modalAlert({ message: `That is not its name, so ${name} was not deleted.` })
    return
  }
  await change(`Deleting ${name}`, (all) => all.remove(id), `Deleted ${name}.`)
}

// ---------- the menu of a project ----------

const menuFor = ref<ProjectEntry | null>(null)
const menuPos = ref({ x: 0, y: 0 })

const menuItems = computed<MenuItem[]>(() => {
  const project = menuFor.value
  if (project === null) return []
  const { role, isArchived } = project
  const forOwner = (item: MenuItem) => (role === 'owner' ? [item] : [])
  const copy = { label: 'Make a Copy…', run: () => handleCopy(project) }
  // Which takes an account.
  const share = user.value !== null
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

/** Opens the menu below its button, or closes it. */
async function toggleMenu(project: ProjectEntry, event: MouseEvent) {
  const button = event.currentTarget as HTMLElement
  const isOpen = menuFor.value?.id === project.id
  // That of another project too. It gives the focus back to its own button, and the next
  // menu to whatever has it as it opens.
  menuFor.value = null
  if (isOpen) return
  await nextTick()
  button.focus()
  const { left, bottom } = button.getBoundingClientRect()
  menuPos.value = { x: left, y: bottom + 2 }
  menuFor.value = project
}

// ---------- signing in and out ----------

const showSignIn = ref(false)
const signInBusy = ref(false)
const signInError = ref<string | null>(null)

function openSignIn() {
  signInError.value = null
  showSignIn.value = true
}

function askToSignInAgain() {
  signInError.value = 'Your session ended. Sign in to carry on.'
  showSignIn.value = true
}

function closeSignIn() {
  showSignIn.value = false
  // Whoever was signed in is not any more, and has those in this browser now.
  if (user.value !== null) void startAgain()
}

/** Loads the page again, but not in the middle of a change. */
const startAgain = () => turns.take(() => {
  restart(true)
  return Promise.resolve()
})

async function handleSignIn(email: string, password: string) {
  if (session.value === null) return
  signInBusy.value = true
  signInError.value = await signInWithPassword(session.value.client, email, password)
  signInBusy.value = false
  if (signInError.value !== null) return
  announceAccountChange()
  await startAgain()
}

async function handleSignOut() {
  if (session.value === null || user.value === null) return
  if (!(await maySignOut(new UnsavedEdits(user.value.id)))) return
  if (await signOut(session.value.client)) announceAccountChange()
  leaveFor(PROJECTS_PAGE)
}

// ---------- the page ----------

// Another tab, or someone else, can have changed the projects.
const onFocus = () => {
  // Which would replace what the dialog says, as after a wrong password.
  if (!showSignIn.value) void refresh()
}
const onPageShow = (e: PageTransitionEvent) => { if (e.persisted) void refresh() }
/** Asks before a change in this browser breaks off. The server completes its own. */
const onBeforeUnload = (e: BeforeUnloadEvent) => {
  if (!isOnServer.value && turns.areTaken()) e.preventDefault()
}
let stopWatchingAccount: () => void

onMounted(() => {
  stopWatchingAccount = onAccountChange(() => { void startAgain() })
  window.addEventListener('focus', onFocus)
  window.addEventListener('pageshow', onPageShow)
  window.addEventListener('beforeunload', onBeforeUnload)
  void refresh()
})

onUnmounted(() => {
  stopWatchingAccount()
  window.removeEventListener('focus', onFocus)
  window.removeEventListener('pageshow', onPageShow)
  window.removeEventListener('beforeunload', onBeforeUnload)
  clearTimeout(retry)
})
</script>

<template>
  <div class="projects-root">
    <header class="header">
      <div class="header-left">
        <a href="index.html">Scamper</a> <span>({{ appVersion }})</span> ⋅
        <span>Projects</span> ⋅
        <a href="docs.html">Docs</a>
      </div>
      <div class="header-right">
        <template v-if="user !== null">
          <span>{{ user.name }}</span>
          <button type="button" class="link" @click="handleSignOut">Sign out</button>
        </template>
        <button v-else-if="canSignIn" type="button" class="link" @click="openSignIn">
          Sign in
        </button>
        <ThemeToggle />
      </div>
    </header>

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
      <p v-else-if="linkToLab !== null && entries !== null" class="banner" role="alert">
        <template v-if="labError !== null">
          Scamper could not open the lab. ({{ labError }}) Load this page again to try once
          more.
        </template>
        <template v-else-if="isOnServer">
          This link does not lead to a lab any more. If you started the lab, your project is in
          the list below. Otherwise, ask your instructor for a new link.
        </template>
        <template v-else-if="canSignIn">
          This is a link to a lab.
          <button type="button" class="link" @click="openSignIn">Sign in</button>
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
      <p v-if="link !== null && joined === null && entries !== null" class="banner" role="alert">
        <template v-if="isLinkDead">
          This link does not lead to a project any more. Ask whoever sent it for a new one.
        </template>
        <template v-else-if="linkError !== null">
          Scamper could not open the project that is shared with you. ({{ linkError }}) Load
          this page again to try once more.
        </template>
        <template v-else-if="canSignIn">
          Someone shares a project with you.
          <button type="button" class="link" @click="openSignIn">Sign in</button>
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
          <template v-else-if="canSignIn">
            If it is in your account,
            <button type="button" class="link" @click="openSignIn">sign in</button>
            to open it.
          </template>
          <template v-else>It may have been deleted, or be on another computer.</template>
        </template>
      </p>
      <p v-if="error !== null" class="banner banner--error" role="alert">{{ error }}</p>
      <p v-if="isAway" class="banner" role="alert">
        The server does not answer at the moment. Scamper keeps trying.
        <template v-if="entries === null">
          <button type="button" class="link" @click="useBrowser">
            Show the projects in this browser instead
          </button>
        </template>
      </p>
      <p :class="{ banner: notice !== '' }" role="status">{{ notice }}</p>

      <template v-if="entries !== null">
        <p v-if="!isOnServer" class="aside">
          These projects are in this browser only.
          <template v-if="canSignIn && (missing ?? link ?? linkToLab) === null">Sign in for those in your account.</template>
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
    <SignInModal
      v-if="session !== null"
      :open="showSignIn"
      :methods="session.methods"
      :busy="signInBusy"
      :error="signInError"
      @password="handleSignIn"
      @close="closeSignIn"
    />
    <ModalHost />
  </div>
</template>

<style>
html,
body,
#app {
  width: 100%;
  min-height: 100%;
  margin: 0;
  padding: 0;
  font-family: var(--font-sans);
  font-size: 1em;
}
</style>

<style scoped>
.header {
  display: flex;
  flex-wrap: wrap;
  justify-content: space-between;
  gap: var(--space-md);
  padding: var(--space-md);
  background: var(--header-bg);
  color: var(--header-fg);
}

.header-left,
.header-right {
  display: flex;
  align-items: center;
  gap: var(--space-sm);
}

.content {
  max-width: 56rem;
  margin: 0 auto;
  padding: var(--space-2xl) var(--space-xl);
}

.title-row {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: var(--space-lg);
  margin-bottom: var(--space-xl);
}

h1 {
  margin: 0;
  margin-inline-end: auto;
  font-size: 1.5rem;
}

.search {
  width: 14rem;
  padding: var(--space-sm) var(--space-md);
  font: inherit;
  color: var(--fg);
  background: var(--surface);
  border: 1px solid var(--border);
  border-radius: var(--radius-md);
}

.new {
  padding: var(--space-sm) var(--space-lg);
  font: inherit;
  font-weight: 600;
  color: var(--accent-fg);
  background: var(--accent);
  border: 1px solid transparent;
  border-radius: var(--radius-md);
  cursor: pointer;
}

.banner {
  margin: 0 0 var(--space-lg);
  padding: var(--space-md) var(--space-lg);
  background: var(--surface-muted);
  border: 1px solid var(--border);
  border-radius: var(--radius-md);
  line-height: var(--leading-normal);
}

p:empty,
.joined p {
  margin: 0;
}

.banner--error {
  background: var(--test-error-bg);
}

.aside {
  color: var(--syntax-comment);
}

.link {
  padding: 0;
  font: inherit;
  color: var(--link);
  text-decoration: underline;
  background: none;
  border: none;
  cursor: pointer;
}

.show-archived {
  margin-block: var(--space-xl) var(--space-md);
}
</style>
