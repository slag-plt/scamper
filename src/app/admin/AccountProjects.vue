<script setup lang="ts">
/** The projects of an account (#920), which an administrator can look at, and take along. */
import { computed } from 'vue'

import type { AccountDetail, AccountProject } from '../../fs/admin'
import { howLongAgo } from '../shared/how-long-ago'
import { adminPageWith } from '../web/page-project'
import { counted } from './run'
import type { Downloads } from './use-downloads'
import { labOf, whoElse } from './who-else'

const props = defineProps<{
  account: AccountDetail
  /** Those that the account owns. */
  projects: AccountProject[]
  /** When they were asked for, which the times are from. */
  now: Date
  downloads: Downloads
}>()

const hasFiles = computed(() => props.projects.some(({ files }) => files > 0))
</script>

<template>
  <section aria-labelledby="projects">
    <h2 id="projects">Projects</h2>
    <p class="aside">
      Only those that {{ account.name }} owns. What others share with them is on the pages of
      their owners.
    </p>

    <table v-if="projects.length > 0">
      <thead>
        <tr>
          <th scope="col">Name</th>
          <th scope="col" class="who">Who else has it</th>
          <th scope="col" class="files">Files</th>
          <th scope="col" class="when">Last change</th>
        </tr>
      </thead>
      <tbody>
        <tr v-for="project in projects" :key="project.id">
          <td class="name">
            <a :href="adminPageWith(account.id, project.id)">{{ project.name }}</a>
            <span v-if="project.isArchived" class="aside">archived</span>
            <!-- Instead of their own columns, where those have no room. -->
            <div class="aside below">
              {{ [whoElse(project), labOf(project), counted(project.files, 'file')]
                .filter((part) => part !== null).join(' · ') }}
            </div>
          </td>
          <td class="who aside">
            <div>{{ whoElse(project) ?? 'Nobody' }}</div>
            <div v-if="project.lab">{{ labOf(project) }}</div>
          </td>
          <td class="aside files">{{ project.files }}</td>
          <td class="aside">
            <time
              :datetime="project.changedAt"
              :title="new Date(project.changedAt).toLocaleString()"
            >{{ howLongAgo(new Date(project.changedAt), now) }}</time>
          </td>
        </tr>
      </tbody>
    </table>
    <p v-else>No projects yet.</p>

    <div v-if="hasFiles" class="row all">
      <button type="button" class="modal-button" @click="downloads.takeAll(account)">
        Download All as Zip
      </button>
      <span>{{ downloads.progress.value }}</span>
    </div>
    <p class="aside">
      {{ account.name }} is not told if you open a project or download the files, but the
      server's log says that you did.
    </p>
  </section>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped src="../shared/page.css"></style>
<style scoped src="../shared/table.css"></style>
<style scoped>
section {
  margin-top: var(--space-2xl);
}

h2 {
  margin: 0;
  font-size: 1.2rem;
}

p,
.who,
.name {
  overflow-wrap: anywhere;
}

.all {
  flex-wrap: wrap;
  margin-top: var(--space-xl);
}

.who {
  width: 35%;
}

.files {
  width: 4rem;
}

.name .below {
  display: none;
  margin: 0;
}

@media (max-width: 40rem) {
  .who,
  .files {
    display: none;
  }

  .name .below {
    display: block;
  }

  .when {
    width: 5.5rem;
  }
}
</style>
