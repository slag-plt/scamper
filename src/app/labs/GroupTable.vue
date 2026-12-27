<script setup lang="ts">
/** The projects that students have started from a lab (#904), and what they do there. */
import type { Group } from '../../fs/labs'
import { howLongAgo } from '../shared/how-long-ago'
import { peopleOf } from './quiet'

defineProps<{
  groups: Group[]
  /** When they were asked for, which the times are from. */
  now: Date
}>()

const emit = defineEmits<{ open: [group: Group] }>()
</script>

<template>
  <table>
    <thead>
      <tr>
        <th scope="col">Group</th>
        <th scope="col" class="file">File</th>
        <th scope="col" class="when">Started</th>
        <th scope="col" class="when">Last edit</th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="group in groups" :key="group.id">
        <td class="name">
          <button
            type="button"
            class="link"
            @click="emit('open', group)"
          >{{ peopleOf(group) }}</button>
        </td>
        <td class="aside file">{{ group.file }}</td>
        <td class="aside">
          <time :datetime="group.startedAt" :title="new Date(group.startedAt).toLocaleString()">
            {{ howLongAgo(new Date(group.startedAt), now) }}
          </time>
        </td>
        <td class="aside">
          <time
            v-if="group.editedAt !== null"
            :datetime="group.editedAt"
            :title="new Date(group.editedAt).toLocaleString()"
          >{{ howLongAgo(new Date(group.editedAt), now) }}</time>
          <template v-else>none yet</template>
        </td>
      </tr>
    </tbody>
  </table>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped src="../shared/table.css"></style>
<style scoped>
.link {
  text-align: start;
}

.file {
  width: 28%;
  overflow-wrap: anywhere;
}

@media (max-width: 40rem) {
  .when {
    width: 22%;
  }
}
</style>
