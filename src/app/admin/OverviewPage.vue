<script setup lang="ts">
/** How the server is doing (#920): how much there is, and whether there is a backup. */
import { computed } from 'vue'

import type { Overview } from '../../fs/admin'
import type { ServerAdmin } from '../../fs/server-admin'
import { formatSize } from '../shared/format-size'
import { howLongAgo } from '../shared/how-long-ago'
import type { useChanges } from '../shared/use-changes'
import { adminPage } from '../web/page-project'
import NoticeForm from './NoticeForm.vue'

const props = defineProps<{
  overview: Overview
  /** When it was asked for. */
  now: Date
  admin: ServerAdmin
  changes: ReturnType<typeof useChanges>
}>()

/** A backup that is older is worth a warning, since one should be made every night. */
const BACKUP_MS = 2 * 24 * 60 * 60 * 1000

const whenWas = (at: string) =>
  `${new Date(at).toLocaleString()} (${howLongAgo(new Date(at), props.now)})`

const facts = computed(() => {
  const { version, startedAt, accounts, files, versions, people, database } = props.overview
  return {
    Version: version,
    'Running since': whenWas(startedAt),
    'With a file open now': people === 0
      ? 'Nobody' : people === 1 ? '1 person' : `${people.toLocaleString()} people`,
    Accounts: accounts.toLocaleString(),
    Files: files.toLocaleString(),
    'Saved versions': versions.toLocaleString(),
    ...(database === null ? {} : {
      'Size of the database': formatSize(database.size),
      'Last backup': database.backupAt === null ? 'Not known' : whenWas(database.backupAt),
    }),
  }
})

/** What is wrong with the last backup, or null if nothing is. */
const warning = computed(() => {
  const { database } = props.overview
  if (database === null) return null
  if (database.backupAt === null) return 'The log has no backup of the database.'
  const at = new Date(database.backupAt)
  return props.now.getTime() - at.getTime() <= BACKUP_MS
    ? null
    : `The last backup is from ${howLongAgo(at, props.now)}.`
})
</script>

<template>
  <h1>Overview</h1>

  <p v-if="warning !== null" class="banner banner--error warning">
    <strong>{{ warning }}</strong>
    To make a backup, run <code>scripts/server/server-dump</code> on the server. “Backups” in
    <code>docs/server-deployment.md</code> says how to have that done every night.
  </p>

  <dl>
    <template v-for="(fact, name) in facts" :key="name">
      <dt>{{ name }}</dt>
      <dd>{{ fact }}</dd>
    </template>
  </dl>

  <p v-if="overview.database === null" class="aside">
    This server has no database. It keeps everything in memory, until it stops.
  </p>
  <p v-else class="aside">
    Backups are made with <code>server-dump</code>, on the server. A copy that someone
    downloads from <a :href="adminPage('database')">Database</a> does not count, since nobody
    can tell whether they still have it.
  </p>

  <NoticeForm :admin="admin" :changes="changes" />
</template>

<style scoped src="../shared/page.css"></style>
<style scoped src="./facts.css"></style>
<style scoped>
.warning {
  margin-top: var(--space-xl);
}
</style>
