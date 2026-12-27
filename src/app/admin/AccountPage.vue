<script setup lang="ts">
/** One account with all that it has (#920), and what an administrator can do with it. */
import { computed, ref } from 'vue'

import type { AccountDetail, AccountProject } from '../../fs/admin'
import { formatSize } from '../shared/format-size'
import { howLongAgo } from '../shared/how-long-ago'
import { YOUR_ACCOUNT } from '../web/page-project'
import { rolesOf } from './account-list'
import AccountProjects from './AccountProjects.vue'
import { logPageWith } from './log-view'
import { counted } from './run'
import type { AccountActions } from './use-account-actions'
import type { Downloads } from './use-downloads'

const props = defineProps<{
  account: AccountDetail
  projects: AccountProject[]
  /** When it was asked for. */
  now: Date
  /** Whether it is that of whoever looks at it. */
  isOwn: boolean
  actions: AccountActions
  downloads: Downloads
}>()

const timeOf = (at: string) => new Date(at).toLocaleString()

const facts = computed(() => {
  const { account, now } = props
  const { activeAt, sessions, files, size, snapshots, histories } = account
  return {
    Address: account.email,
    Role: rolesOf(account) || 'None',
    'Last active': activeAt === null
      ? account.isUnused ? 'Never' : 'Not known'
      : `${timeOf(activeAt)} (${howLongAgo(new Date(activeAt), now)})`,
    'Signed in': sessions === 0 ? 'Nowhere' : `In ${counted(sessions, 'browser')}`,
    Projects: account.projects.toString(),
    Files: `${files.toString()} (${formatSize(size)})`,
    'Save history': `${counted(snapshots, 'version')} of ${counted(histories, 'file')}`,
    Created: timeOf(account.createdAt),
    'Last changed': timeOf(account.updatedAt),
    Id: account.id,
  }
})

const renameButton = ref<HTMLButtonElement | null>(null)

/** Puts the focus on what is always there. */
defineExpose({ focus: () => { renameButton.value?.focus() } })
</script>

<template>
  <h1>{{ account.name }}</h1>

  <div class="row actions">
    <button ref="renameButton" type="button" class="modal-button" @click="actions.rename(account)">
      Rename…
    </button>
    <button
      v-if="!account.isAdministrator"
      type="button"
      class="modal-button"
      @click="actions.changeAddress(account)"
    >
      Change Address…
    </button>
    <button
      v-if="!account.isAdministrator"
      type="button"
      class="modal-button"
      @click="actions.resetPasswords([account])"
    >
      Reset Password…
    </button>
    <button
      v-if="account.isInstructor"
      type="button"
      class="modal-button"
      @click="actions.endInstructor(account)"
    >
      End Running Labs…
    </button>
    <button v-else type="button" class="modal-button" @click="actions.makeInstructor(account)">
      Make Instructor
    </button>
    <template v-if="!account.isAdministrator">
      <button type="button" class="modal-button" @click="actions.signOut(account)">
        Sign Out Everywhere…
      </button>
      <button type="button" class="modal-button" @click="actions.remove(account)">
        Delete…
      </button>
    </template>
  </div>

  <dl>
    <template v-for="(fact, name) in facts" :key="name">
      <dt>{{ name }}</dt>
      <dd>{{ fact }}</dd>
    </template>
  </dl>

  <p><a :href="logPageWith({ person: account.id })">Their entries in the log</a></p>

  <p v-if="isOwn" class="aside">
    You change your own password in <a :href="YOUR_ACCOUNT">Your account</a>.
  </p>
  <p v-if="account.isAdministrator" class="aside">
    An administrator gets a new password, which also signs them out everywhere, only on the
    server's command line, with <code>scripts/server/user-chpwd {{ account.email }}</code>. To
    change their address or delete the account, use <code>user-chemail</code> or
    <code>user-delete</code> there.
  </p>
  <p class="aside">
    Who administers this server is only changed on its command line, with
    <code>scripts/server/user-admin {{ account.email }}
      {{ account.isAdministrator ? 'off' : 'on' }}</code>.
  </p>

  <AccountProjects :account="account" :projects="projects" :now="now" :downloads="downloads" />
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped src="../shared/page.css"></style>
<style scoped>
h1 {
  overflow-wrap: anywhere;
}

.actions {
  flex-wrap: wrap;
  margin: var(--space-xl) 0;
}

dl {
  display: grid;
  grid-template-columns: max-content 1fr;
  gap: var(--space-md) var(--space-2xl);
  margin: var(--space-2xl) 0;
}

dt {
  color: var(--syntax-comment);
}

dd {
  margin: 0;
  overflow-wrap: anywhere;
}

code {
  font-family: var(--font-mono);
  font-size: var(--text-md);
  overflow-wrap: anywhere;
}
</style>
