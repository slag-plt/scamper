<script setup lang="ts">
/** A copy of the whole database, to download (#920). */
import { ref } from 'vue'

import type { Overview } from '../../fs/admin'
import type { ServerAdmin } from '../../fs/server-admin'
import { formatSize } from '../shared/format-size'
import CopyDatabase from './CopyDatabase.vue'

defineProps<{
  admin: ServerAdmin
  overview: Overview
  /** The address that whoever is here signs in with. */
  email: string
}>()

const emit = defineEmits<{
  /** It did not work, which can be since one may not do that any more. */
  failed: []
}>()

const isCopying = ref(false)
/** What was done last, which a screen reader reads out. */
const notice = ref('')

function finish(done: string) {
  isCopying.value = false
  notice.value = done
}

/** @returns what to say of this if one cannot go on, or nothing if there is no need */
const report = () =>
  isCopying.value ? 'You were interrupted. No copy of the database was downloaded.' : ''

defineExpose({ report })
</script>

<template>
  <h1>Database</h1>

  <p v-if="overview.database === null">
    This server has no database, so there is nothing to copy. It keeps everything in memory,
    until it stops.
  </p>
  <template v-else>
    <p>
      A copy has all that is on this server: every student’s files with their saved versions,
      all accounts, labs and projects, the log, and the hashes of all passwords. Keep it as
      safe as the server itself, and delete it once you do not need it any more.
    </p>
    <p>
      <button type="button" class="modal-button" @click="notice = ''; isCopying = true">
        Download Copy…
      </button>
    </p>
    <p :class="{ banner: notice !== '' }" role="status">{{ notice }}</p>

    <p class="aside">
      The database takes {{ formatSize(overview.database.size) }}, and a copy is compressed.
      The log notes who downloads one. On the Overview it does not count as a backup, since
      nobody can tell whether you still have it.
    </p>
    <h2>Putting a copy back</h2>
    <p>
      This page cannot do that, since it replaces all that is on the server. Run
      <code>scripts/server/server-restore</code> there, with the name of the file.
    </p>

    <CopyDatabase
      v-if="isCopying"
      :admin="admin"
      :email="email"
      @failed="emit('failed')"
      @close="finish"
    />
  </template>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped src="../shared/page.css"></style>
<style scoped src="./facts.css"></style>
<style scoped>
p {
  max-width: 42rem;
  line-height: var(--leading-normal);
}

h2 {
  margin: var(--space-2xl) 0 0;
  font-size: 1rem;
}
</style>
