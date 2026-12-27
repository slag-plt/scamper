<script setup lang="ts">
import type { ProjectEntry } from '../../fs/projects'
import { howLongAgo } from '../shared/how-long-ago'
import { whoHas } from '../web/in-words'
import { ideWith } from '../web/page-project'

defineProps<{
  projects: ProjectEntry[]
  /** Whether others can have projects too, which those in a browser are not for. */
  showsWho: boolean
  /** When the list was asked for, which the times are from. */
  now: Date
  /** The id of the project whose menu is open, if one is. */
  menuFor?: string
}>()

const emit = defineEmits<{
  menu: [project: ProjectEntry, event: MouseEvent]
}>()
</script>

<template>
  <table>
    <thead>
      <tr>
        <th scope="col">Name</th>
        <th v-if="showsWho" scope="col" class="who">Who has it</th>
        <th scope="col" class="when">Last change</th>
        <th scope="col" class="actions" aria-label="Actions"></th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="project in projects" :key="project.id">
        <td class="name">
          <a :href="ideWith(project.id)">{{ project.name }}</a>
          <span v-if="project.isScratch" class="aside">always here, and only yours</span>
        </td>
        <td v-if="showsWho" class="who aside">{{ whoHas(project) }}</td>
        <td class="aside">
          <time :datetime="project.changedAt" :title="new Date(project.changedAt).toLocaleString()">
            {{ howLongAgo(new Date(project.changedAt), now) }}
          </time>
        </td>
        <td class="actions">
          <button
            v-if="!project.isScratch"
            type="button"
            class="icon-button fa-solid fa-ellipsis-vertical"
            :title="`Actions for ${project.name}`"
            :aria-label="`Actions for ${project.name}`"
            aria-haspopup="menu"
            :aria-expanded="menuFor === project.id"
            @mousedown.stop
            @click.stop="emit('menu', project, $event)"
          ></button>
        </td>
      </tr>
    </tbody>
  </table>
</template>

<style scoped src="../shared/table.css"></style>
<style scoped>
.who {
  width: 30%;
  /* People can choose a long name. */
  overflow-wrap: anywhere;
}

/* The names keep half of a narrow window. */
@media (max-width: 40rem) {
  .who,
  .when {
    width: 20%;
  }
}
</style>
