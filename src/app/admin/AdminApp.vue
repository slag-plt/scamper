<script setup lang="ts">
import { computed, nextTick, ref, shallowRef, watch } from 'vue'

import type {
  AccountDetail,
  AccountEntry,
  AccountProject,
  LogQuery,
  Overview,
} from '../../fs/admin'
import { ServerAdmin } from '../../fs/server-admin'
import { isNotSignedIn } from '../../fs/session'
import PageHeader from '../shared/PageHeader.vue'
import { useAccount } from '../shared/use-account'
import { useChanges } from '../shared/use-changes'
import { messageOf, useFresh } from '../shared/use-fresh'
import { useServer } from '../shared/use-server'
import ModalHost from '../web/components/ModalHost.vue'
import { activeModal, dismissModal } from '../web/composables/use-modals'
import {
  accountInAddress,
  ADMIN_PAGES,
  adminPage,
  adminPageInAddress,
  adminPageWith,
  leaveFor,
  projectInAddress,
  type AdminPage,
} from '../web/page-project'
import { Turns } from '../web/turns'
import AccountList from './AccountList.vue'
import AccountPage from './AccountPage.vue'
import DatabasePage from './DatabasePage.vue'
import LogPage from './LogPage.vue'
import OverviewPage from './OverviewPage.vue'
import { keepInPage, pageState } from './page-state'
import ProjectFiles from './ProjectFiles.vue'
import RunDialog from './RunDialog.vue'
import { useAccountActions } from './use-account-actions'
import { useDownloads } from './use-downloads'

/*
 * What the administrators of this server have (#920): the page that its address says, which
 * is the overview unless it says one. Nothing leads here, to /admin.
 */

const NAMES: Record<AdminPage, string> =
  { overview: 'Overview', accounts: 'Accounts', log: 'Log', database: 'Database' }

const page = adminPageInAddress()
/** The account whose page it is, if it is that of one. */
const id = accountInAddress()
const projectId = projectInAddress()

const turns = new Turns()
const account = useAccount(turns)
const { server, isKnown, find } = useServer(account, 'Sign in as an administrator.')
const admin = computed(() => server.value && new ServerAdmin(server.value.serverUrl))

/** Whether whoever is here administers the server, or null while that is not known. */
const isAdministrator = ref<boolean | null>(null)
/** For the page with that name, and that of the database. */
const overview = shallowRef<Overview | null>(null)
/** All accounts, for the list, and to find someone in the log. */
const accounts = shallowRef<AccountEntry[] | null>(null)
/** The one in the address, or null if there is none. */
const detail = shallowRef<AccountDetail | null>(null)
/** The projects that it owns. */
const projects = shallowRef<AccountProject[]>([])
const project = computed(() => projects.value.find((each) => each.id === projectId))
/** When that was asked for. */
const now = ref(new Date())

/** Whether the account is gone by what one did here, which is no news then. */
let isLeaving = false
/** The part of the page that is shown, which can have more to ask for. */
const shownPart = ref<{ focus: () => void; look?: () => Promise<void> } | null>(null)

const { isAway, error, refresh, attempt } = useFresh(account, () => whileSignedIn(async () => {
  if (isLeaving) return
  await find()
  if (admin.value === null) return
  if (page === 'overview' || page === 'database') {
    overview.value = noteRole(await admin.value.overview()) ?? null
  } else if (id === null) {
    accounts.value = noteRole(await admin.value.accounts()) ?? null
  } else {
    const found = await admin.value.account(id)
    if (found) projects.value = await admin.value.projects(id)
    detail.value = noteRole(found) ?? null
  }
  now.value = new Date()
  await nextTick()
  await shownPart.value?.look?.()
}), (e) => `Scamper cannot show this page. (${messageOf(e)})`)

/** @returns the entries that `query` asks for, or undefined for someone who may not see them */
const askLog = (query: LogQuery) => whileSignedIn(async () =>
  admin.value === null ? undefined : noteRole(await admin.value.log(query)))

/** @returns `answer`, which also says whether one may see any of this */
function noteRole<T>(answer: T | undefined): T | undefined {
  isAdministrator.value = answer !== undefined
  return answer
}

/** Does `action`, and hides everything if one is not signed in any more. */
async function whileSignedIn<T>(action: () => Promise<T>): Promise<T> {
  try {
    return await action()
  } catch (e) {
    if (isNotSignedIn(e)) isAdministrator.value = null
    throw e
  }
}

const changes = useChanges(account, turns, refresh, () => shownPart.value)
const { notice, update } = changes
const actions = useAccountActions(admin, changes, refresh, () => {
  isLeaving = true
  leaveFor(adminPageWith(null), 'replace')
})
const { run } = actions
const downloads = useDownloads(admin, changes)

async function endRun() {
  run.value = null
  await update()
}

/** What one can be interrupted in. */
const underWay = ref<{ report: () => string } | null>(null)
/** What was done before one could not go on, which one sees again after signing in. */
const cutOff = ref(pageState().cutOff ?? '')

// Nothing of anyone stays for someone who may not see it any more, such as a password.
watch(isAdministrator, (isOne) => {
  if (isOne === true) {
    keepInPage({ cutOff: undefined })
    return
  }
  cutOff.value = underWay.value?.report() ?? cutOff.value
  keepInPage({ cutOff: cutOff.value })
  overview.value = null
  accounts.value = null
  detail.value = null
  projects.value = []
  run.value = null
  notice.value = ''
  while (activeModal.value !== null) dismissModal()
})

watch([detail, project], ([account, project]) => {
  document.title = [project?.name, account?.name ?? NAMES[page], 'Scamper']
    .filter((name) => name !== undefined).join(' · ')
}, { immediate: true })
</script>

<template>
  <div>
    <PageHeader page="" :has-labs="false" :account="account" />

    <main class="content">
      <nav aria-label="Administration">
        <a
          v-for="each in ADMIN_PAGES"
          :key="each"
          :href="adminPage(each)"
          :aria-current="each === page && id === null ? 'page' : undefined"
          >{{ NAMES[each] }}</a
        >
      </nav>
      <div v-if="isAdministrator !== true" class="title-row">
        <h1>{{ NAMES[page] }}</h1>
      </div>
      <p v-if="projectId !== null && detail !== null" class="path">
        <a :href="adminPageWith(id)">{{ detail.name }}</a><span aria-hidden="true"> ›</span>
      </p>

      <p v-if="error !== null" class="banner banner--error" role="alert">{{ error }}</p>
      <p v-if="isAway" class="banner" role="alert">
        <template v-if="isAdministrator">Not up to date.</template>
        The server does not answer at the moment. Scamper keeps trying.
      </p>
      <p v-if="cutOff !== ''" class="banner">{{ cutOff }}</p>
      <p v-if="id !== null" :class="{ banner: notice !== '' }" role="status">{{ notice }}</p>

      <p v-if="isKnown && server === null" class="banner">
        <template v-if="account.canSignIn">
          <button type="button" class="link" @click="account.askToSignIn()">Sign in</button>
          as an administrator to see the {{ page }}.
        </template>
        <template v-else>
          This page needs a server with accounts, and this copy of Scamper has none.
        </template>
      </p>
      <p v-else-if="isAdministrator === false" class="banner">
        This page is only for the administrators of this server, and your account is not one of
        theirs.
      </p>
      <OverviewPage
        v-else-if="page === 'overview' && admin !== null && overview !== null"
        :overview="overview"
        :now="now"
        :admin="admin"
        :changes="changes"
      />
      <DatabasePage
        v-else-if="admin !== null && overview !== null"
        ref="underWay"
        :admin="admin"
        :overview="overview"
        :email="account.user?.email ?? ''"
        @failed="refresh"
      />
      <LogPage
        v-else-if="page === 'log' && accounts !== null"
        :accounts="accounts"
        :now="now"
        :attempt="attempt"
        :ask="askLog"
      />
      <AccountList
        v-else-if="accounts !== null"
        ref="shownPart"
        :accounts="accounts"
        :now="now"
        :actions="actions"
      />
      <AccountPage
        v-else-if="detail !== null && projectId === null"
        ref="shownPart"
        :account="detail"
        :projects="projects"
        :now="now"
        :is-own="detail.id === account.user?.id"
        :actions="actions"
        :downloads="downloads"
      />
      <ProjectFiles
        v-else-if="admin !== null && detail !== null && project !== undefined"
        ref="shownPart"
        :account="detail"
        :project="project"
        :files="admin.filesOf(detail.id, project.id)"
        :now="now"
        :downloads="downloads"
        @failed="refresh"
      />
      <p v-else-if="detail !== null" class="banner" role="alert">
        There is no such project of {{ detail.name }}. It may have been deleted.
      </p>
      <p v-else-if="isAdministrator" class="banner" role="alert">
        There is no such account. It may have been deleted.
      </p>
      <p v-else-if="!isAway && error === null && !account.isDialogOpen" class="aside">
        Loading…
      </p>
    </main>

    <RunDialog
      v-if="run !== null"
      ref="underWay"
      :key="run.id"
      :run="run"
      :turns="turns"
      @failed="refresh"
      @close="endRun"
    />
    <ModalHost />
  </div>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped>
.path {
  overflow-wrap: anywhere;
}

nav {
  display: flex;
  flex-wrap: wrap;
  gap: var(--space-xl);
  margin-bottom: var(--space-xl);
}

[aria-current] {
  font-weight: 600;
  color: inherit;
  text-decoration: none;
}
</style>
