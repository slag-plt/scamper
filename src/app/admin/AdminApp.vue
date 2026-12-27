<script setup lang="ts">
import { computed, ref, shallowRef, watch } from 'vue'

import type { AccountDetail, AccountEntry } from '../../fs/admin'
import { ServerAdmin } from '../../fs/server-admin'
import { isNotSignedIn } from '../../fs/session'
import PageHeader from '../shared/PageHeader.vue'
import { useAccount } from '../shared/use-account'
import { useChanges } from '../shared/use-changes'
import { messageOf, useFresh } from '../shared/use-fresh'
import { useServer } from '../shared/use-server'
import ModalHost from '../web/components/ModalHost.vue'
import { activeModal, dismissModal } from '../web/composables/use-modals'
import { accountInAddress, adminPageWith, leaveFor } from '../web/page-project'
import { Turns } from '../web/turns'
import AccountList from './AccountList.vue'
import AccountPage from './AccountPage.vue'
import { keepInPage, pageState } from './page-state'
import RunDialog from './RunDialog.vue'
import { useAccountActions } from './use-account-actions'

/*
 * The accounts of this server, for its administrators (#920), or one of them, if the page's
 * address has one. Nothing leads to this page, which is at /admin.
 */

const id = accountInAddress()

const turns = new Turns()
const account = useAccount(turns)
const { server, isKnown, find } = useServer(account, 'Sign in as an administrator.')
const admin = computed(() => server.value && new ServerAdmin(server.value.serverUrl))

/** Whether whoever is here administers the server, or null while that is not known. */
const isAdministrator = ref<boolean | null>(null)
/** All accounts, for the list. */
const accounts = shallowRef<AccountEntry[] | null>(null)
/** The one in the address, or null if there is none. */
const detail = shallowRef<AccountDetail | null>(null)
/** When that was asked for. */
const now = ref(new Date())

/** Whether the account is gone by what one did here, which is no news then. */
let isLeaving = false

const { isAway, error, refresh } = useFresh(account, async () => {
  if (isLeaving) return
  await find()
  if (admin.value === null) return
  try {
    const found = await (id === null ? admin.value.accounts() : admin.value.account(id))
    isAdministrator.value = found !== undefined
    if (Array.isArray(found)) accounts.value = found
    else detail.value = found ?? null
  } catch (e) {
    if (isNotSignedIn(e)) isAdministrator.value = null
    throw e
  }
  now.value = new Date()
}, (e) => `Scamper cannot show the accounts. (${messageOf(e)})`)

const shownPart = ref<{ focus: () => void } | null>(null)
const changes = useChanges(account, turns, refresh, () => shownPart.value)
const { notice, keepFocus } = changes
const actions = useAccountActions(admin, changes, refresh, () => {
  isLeaving = true
  leaveFor(adminPageWith(null), 'replace')
})
const { run } = actions

async function endRun() {
  run.value = null
  await refresh()
  await keepFocus()
}

const runDialog = ref<{ report: () => string } | null>(null)
/** What was done before one could not go on, which one sees again after signing in. */
const cutOff = ref(pageState().cutOff ?? '')

// Nothing of anyone stays for someone who may not see it any more, such as a password.
watch(isAdministrator, (isOne) => {
  if (isOne === true) {
    keepInPage({ cutOff: undefined })
    return
  }
  cutOff.value = runDialog.value?.report() ?? cutOff.value
  keepInPage({ cutOff: cutOff.value })
  accounts.value = null
  detail.value = null
  run.value = null
  notice.value = ''
  while (activeModal.value !== null) dismissModal()
})

const { title } = document
watch(detail, (now) => {
  document.title = now === null ? title : `${now.name} · Scamper`
})
</script>

<template>
  <div>
    <PageHeader page="" :has-labs="false" :account="account" />

    <main class="content">
      <p v-if="id !== null"><a :href="adminPageWith(null)">All accounts</a></p>
      <div v-if="isAdministrator !== true" class="title-row"><h1>Accounts</h1></div>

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
          as an administrator to see the accounts.
        </template>
        <template v-else>
          This page needs a server with accounts, and this copy of Scamper has none.
        </template>
      </p>
      <p v-else-if="isAdministrator === false" class="banner">
        This page is only for the administrators of this server, and your account is not one of
        theirs.
      </p>
      <AccountList
        v-else-if="accounts !== null"
        ref="shownPart"
        :accounts="accounts"
        :now="now"
        :actions="actions"
      />
      <AccountPage
        v-else-if="detail !== null"
        ref="shownPart"
        :account="detail"
        :now="now"
        :is-own="detail.id === account.user?.id"
        :actions="actions"
      />
      <p v-else-if="isAdministrator" class="banner" role="alert">
        There is no such account. It may have been deleted.
      </p>
      <p v-else-if="!isAway && error === null && !account.isDialogOpen" class="aside">
        Loading…
      </p>
    </main>

    <RunDialog
      v-if="run !== null"
      ref="runDialog"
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
