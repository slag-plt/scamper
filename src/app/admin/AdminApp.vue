<script setup lang="ts">
import { computed, ref, shallowRef } from 'vue'

import type { AccountEntry } from '../../fs/admin'
import { ServerAdmin } from '../../fs/server-admin'
import { isNotSignedIn } from '../../fs/session'
import PageHeader from '../shared/PageHeader.vue'
import { useAccount } from '../shared/use-account'
import { messageOf, useFresh } from '../shared/use-fresh'
import { useServer } from '../shared/use-server'
import ModalHost from '../web/components/ModalHost.vue'
import { Turns } from '../web/turns'
import { found, type Audience } from './account-list'
import AccountTable from './AccountTable.vue'

/*
 * The accounts of this server, for its administrators (#920). Nothing leads to this page,
 * which is at /admin.
 */

const account = useAccount(new Turns())
const { server, isKnown, find } = useServer(account, 'Sign in as an administrator.')

/**
 * All accounts, or undefined for whoever is no administrator. Null until they are here, and
 * again once the session has ended.
 */
const accounts = shallowRef<AccountEntry[] | null | undefined>(null)
/** When they were asked for. */
const now = ref(new Date())

const { isAway, error } = useFresh(account, async () => {
  await find()
  if (server.value === null) return
  try {
    accounts.value = await new ServerAdmin(server.value.serverUrl).accounts()
  } catch (e) {
    if (isNotSignedIn(e)) accounts.value = null
    throw e
  }
  now.value = new Date()
}, (e) => `Scamper cannot show the accounts. (${messageOf(e)})`)

const search = ref('')
const audience = ref<Audience>('everyone')
const shown = computed(() => found(accounts.value ?? [], search.value, audience.value))

const count = computed(() => {
  const all = accounts.value?.length ?? 0
  if (shown.value.length === 0) return 'Nobody found.'
  const accountsInAll = `${all} ${all === 1 ? 'account' : 'accounts'}`
  return shown.value.length === all ? accountsInAll : `${shown.value.length} of ${accountsInAll}`
})
</script>

<template>
  <div>
    <PageHeader page="" :has-labs="false" :account="account" />

    <main class="content">
      <div class="title-row">
        <h1>Accounts</h1>
        <template v-if="accounts">
          <input
            v-model="search"
            type="search"
            class="text-input"
            placeholder="Search…"
            aria-label="Search names and addresses"
          />
          <select v-model="audience" class="text-input" aria-label="Whose accounts">
            <option value="everyone">Everyone</option>
            <option value="instructors">Instructors</option>
            <option value="administrators">Administrators</option>
          </select>
        </template>
      </div>

      <p v-if="error !== null" class="banner banner--error" role="alert">{{ error }}</p>
      <p v-if="isAway" class="banner" role="alert">
        <template v-if="accounts">Not up to date.</template>
        The server does not answer at the moment. Scamper keeps trying.
      </p>

      <p v-if="isKnown && server === null" class="banner">
        <template v-if="account.canSignIn">
          <button type="button" class="link" @click="account.askToSignIn()">Sign in</button>
          as an administrator to see the accounts.
        </template>
        <template v-else>
          This page needs a server with accounts, and this copy of Scamper has none.
        </template>
      </p>
      <p v-else-if="accounts === undefined" class="banner">
        This page is only for the administrators of this server, and your account is not one of
        theirs.
      </p>
      <template v-else-if="accounts !== null">
        <p class="aside" role="status">{{ count }}</p>
        <!-- Which remembers how it is sorted. -->
        <AccountTable v-show="shown.length > 0" :accounts="shown" :now="now" />
      </template>
      <p v-else-if="!isAway && error === null && !account.isDialogOpen" class="aside">
        Loading…
      </p>
    </main>

    <ModalHost />
  </div>
</template>

<style scoped src="../shared/page.css"></style>
