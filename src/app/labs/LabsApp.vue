<script setup lang="ts">
import {
  computed,
  defineAsyncComponent,
  onMounted,
  onUnmounted,
  ref,
  shallowRef,
  watch,
} from 'vue'

import type { LabDetail, LabEntry } from '../../fs/labs'
import { ServerProjects } from '../../fs/server-projects'
import PageHeader from '../shared/PageHeader.vue'
import { useAccount } from '../shared/use-account'
import { useChanges } from '../shared/use-changes'
import { useFresh } from '../shared/use-fresh'
import { useRowMenu } from '../shared/use-row-menu'
import ModalHost from '../web/components/ModalHost.vue'
import PopupMenu from '../web/components/PopupMenu.vue'
import { activeModal } from '../web/composables/use-modals'
import { labInAddress, LABS_PAGE, leaveFor } from '../web/page-project'
import { serverProjects, serverSession } from '../web/server-session'
import { Turns } from '../web/turns'
import InstructorsDialog from './InstructorsDialog.vue'
import LabTable from './LabTable.vue'
import { useLabActions } from './use-lab-actions'

/*
 * The labs that an instructor runs (#904), or one of them with what its students have
 * started, if the page's address has a lab.
 */

// It has the editor and the live connection, which the list of labs does without.
const loadDashboard = () => import('./LabDashboard.vue')
const LabDashboard = defineAsyncComponent(loadDashboard)

/** How often to ask what the students of a lab do. */
const ASK_EVERY_MS = 3000

const id = labInAddress()
// Before the first group has started: by then there can be a new release, without it.
if (id !== null) void loadDashboard().catch(() => undefined)

const turns = new Turns()
const account = useAccount(turns)

/** Where the labs are, once somebody is signed in. */
const projects = shallowRef<ServerProjects | null>(null)
/** Whether that has been found out. */
const isKnown = ref(false)

/** Whether one may make labs, and those that there are. */
const list = shallowRef<{ isInstructor: boolean; labs: LabEntry[] } | null>(null)
/** The lab in the address, null until it is here, or undefined if there is none. */
const detail = shallowRef<LabDetail | null | undefined>(null)
/** When the server said that. For a lab by its clock, or a fast one here would call all quiet. */
const now = ref(new Date())

const lab = computed(() => detail.value?.lab ?? null)
const hasContent = computed(() => list.value !== null || lab.value !== null)

/** Whether the lab is gone by what one did here, which is no news then. */
let isLeaving = false

const { isAway, error, refresh } = useFresh(account, async () => {
  if (isLeaving) return
  if (projects.value === null) await find()
  const labs = projects.value?.labs
  if (labs === undefined) return
  if (id === null) list.value = await labs.list()
  else detail.value = await labs.describe(id)
  now.value = new Date(detail.value?.now ?? Date.now())
}, (reason) => `Scamper cannot show your labs. (${reason})`)

let hasAskedToSignIn = false

async function find() {
  const found = await serverProjects()
  account.session = serverSession()
  if (found instanceof ServerProjects) projects.value = found
  else if (account.canSignIn && !hasAskedToSignIn) {
    hasAskedToSignIn = true
    account.askToSignIn('Sign in to see your labs.')
  }
  isKnown.value = true
}

/** Asks again what the students do, unless nobody is looking, or a dialog is open. */
const askAgain = () => {
  const isBusy = account.isDialogOpen || activeModal.value !== null
  if (lab.value !== null && !document.hidden && !isBusy) void refresh()
}

let asking: ReturnType<typeof setInterval> | undefined
onMounted(() => {
  asking = setInterval(askAgain, ASK_EVERY_MS)
  document.addEventListener('visibilitychange', askAgain)
})
onUnmounted(() => {
  clearInterval(asking)
  document.removeEventListener('visibilitychange', askAgain)
})

// ---------- what one can do ----------

const newButton = ref<HTMLButtonElement | null>(null)
const menuButton = ref<HTMLButtonElement | null>(null)
const changes = useChanges(account, turns, refresh, () => newButton.value ?? menuButton.value)
const { notice, reportChange } = changes
const { staffedLab, create, changeStarter, copyLink, menuOf } =
  useLabActions(account, projects, changes, () => {
    if (id === null) return
    isLeaving = true
    leaveFor(LABS_PAGE, 'replace')
  })

const { menuFor, menuPos, toggleMenu } = useRowMenu<LabEntry>()
const menuItems = computed(() => (menuFor.value === null ? [] : menuOf(menuFor.value)))

watch(lab, (now) => {
  if (now !== null) {
    document.title = `${now.name} · Scamper`
  } else {
    menuFor.value = null
    staffedLab.value = null
  }
})
</script>

<template>
  <div>
    <PageHeader :page="id === null ? 'Labs' : ''" :has-labs="true" :account="account" />

    <main class="content" :class="{ 'content--wide': id !== null }">
      <div class="title-row">
        <h1>{{ id === null ? 'Labs' : lab?.name ?? 'Lab' }}</h1>
        <button
          v-if="list?.isInstructor"
          ref="newButton"
          type="button"
          class="new"
          @click="create"
        >
          New Lab…
        </button>
        <div v-if="lab !== null" class="buttons">
          <button v-if="lab.link !== null" type="button" class="new" @click="copyLink(lab)">
            Copy Link
          </button>
          <button
            ref="menuButton"
            type="button"
            class="icon-button fa-solid fa-ellipsis-vertical"
            :title="`Actions for ${lab.name}`"
            :aria-label="`Actions for ${lab.name}`"
            aria-haspopup="menu"
            :aria-expanded="menuFor !== null"
            @mousedown.stop
            @click.stop="toggleMenu(lab, $event)"
          ></button>
        </div>
      </div>

      <p v-if="error !== null" class="banner banner--error" role="alert">{{ error }}</p>
      <p v-if="isAway" class="banner" role="alert">
        <template v-if="hasContent">Not up to date.</template>
        The server does not answer at the moment. Scamper keeps trying.
      </p>
      <p :class="{ banner: notice !== '' }" role="status">{{ notice }}</p>

      <template v-if="isKnown && projects === null">
        <p v-if="account.canSignIn" class="banner">
          <button type="button" class="link" @click="account.askToSignIn()">Sign in</button>
          to see your labs.
        </p>
        <p v-else class="banner">
          Labs take a server with accounts, and this copy of Scamper has none.
        </p>
      </template>

      <template v-else-if="list !== null">
        <LabTable
          v-if="list.labs.length > 0"
          :labs="list.labs"
          :now="now"
          :menu-for="menuFor?.id"
          @menu="toggleMenu"
          @copy-link="copyLink"
          @change-starter="changeStarter"
        />
        <p v-else-if="list.isInstructor">
          No labs yet. New Lab… makes one, and gives you a link for your students.
        </p>
        <p v-else>
          Only instructors run labs. The administrator of this server decides who is one.
        </p>
      </template>

      <template v-else-if="detail">
        <p class="aside">
          {{ detail.groups.length }} {{ detail.groups.length === 1 ? 'group' : 'groups' }}.
          <template v-if="!detail.lab.isOwner">From {{ detail.lab.owner }}.</template>
          <template v-if="detail.lab.link === null">
            The link has ended, so nobody else can start. Students can take their projects out
            of the lab.
          </template>
          <template v-else-if="detail.lab.starter === null">New students start with no files.</template>
          <template v-else-if="detail.lab.starter !== 'gone'">
            New students start with a copy of {{ detail.lab.starter.name }}.
          </template>
        </p>
        <p v-if="detail.lab.link !== null && detail.lab.starter === 'gone'" class="banner">
          The starter is gone, so new students start empty.
          <button
            v-if="detail.lab.isOwner"
            type="button"
            class="link"
            @click="changeStarter(detail.lab)"
          >Change Starter</button>
        </p>
        <LabDashboard
          v-if="detail.groups.length > 0 && projects !== null"
          :lab-id="detail.lab.id"
          :lab-name="detail.lab.name"
          :groups="detail.groups"
          :now="now"
          :server-url="projects.serverUrl"
          :is-away="isAway"
          @signed-out="refresh"
        />
        <p v-else-if="detail.lab.link !== null">
          Nobody has started yet. Copy the link, and send it to your students.
        </p>
      </template>
      <p v-else-if="detail === undefined" class="banner" role="alert">
        This lab is not here any more. It was deleted, or you do not run it.
        <a :href="LABS_PAGE">See your labs</a>
      </p>

      <p v-else-if="!isAway && error === null" class="aside">Loading…</p>
    </main>

    <PopupMenu
      v-if="menuFor !== null"
      :x="menuPos.x"
      :y="menuPos.y"
      :items="menuItems"
      @close="menuFor = null"
    />
    <InstructorsDialog
      v-if="staffedLab !== null && projects !== null"
      :lab="staffedLab"
      :labs="projects.labs"
      :on-problem="(e) => { reportChange('Showing the instructors', e) }"
      @close="staffedLab = null"
    />
    <ModalHost />
  </div>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped>
/* For as many tiles as fit. */
.content--wide {
  max-width: 120rem;
}

.buttons {
  display: flex;
  gap: var(--space-md);
}
</style>
