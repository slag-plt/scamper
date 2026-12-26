<script setup lang="ts">
/** The labs that one runs (#904). */
import type { LabEntry } from '../../fs/labs'
import { howLongAgo } from '../shared/how-long-ago'
import { labsPageWith } from '../web/page-project'

defineProps<{
  labs: LabEntry[]
  /** When the list was asked for, which the times are from. */
  now: Date
  /** The id of the lab whose menu is open, if one is. */
  menuFor?: string
}>()

const emit = defineEmits<{
  menu: [lab: LabEntry, event: MouseEvent]
  copyLink: [lab: LabEntry]
  changeStarter: [lab: LabEntry]
}>()
</script>

<template>
  <table>
    <thead>
      <tr>
        <th scope="col">Name</th>
        <th scope="col" class="starter">Starter</th>
        <th scope="col" class="groups">Groups</th>
        <th scope="col" class="lab-link">Link</th>
        <th scope="col" class="when">Last edit</th>
        <th scope="col" class="actions" aria-label="Actions"></th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="lab in labs" :key="lab.id">
        <td class="name">
          <a :href="labsPageWith(lab.id)">{{ lab.name }}</a> <span
            v-if="!lab.isOwner"
            class="aside"
          >from {{ lab.owner }}</span>
        </td>
        <td class="aside starter">
          <template v-if="lab.starter === 'gone' && lab.link !== null">
            The starter is gone, so new students start empty.
            <button
              v-if="lab.isOwner"
              type="button"
              class="link"
              :aria-label="`Change Starter of ${lab.name}`"
              @click="emit('changeStarter', lab)"
            >Change Starter</button>
          </template>
          <template v-else>
            {{ lab.starter === 'gone' ? 'gone' : lab.starter?.name ?? 'none' }}
          </template>
        </td>
        <td class="aside groups">{{ lab.groups }}</td>
        <td class="aside lab-link">
          <button
            v-if="lab.link !== null"
            type="button"
            class="link"
            :aria-label="`Copy link of ${lab.name}`"
            @click="emit('copyLink', lab)"
          >Copy link</button>
          <template v-else>ended</template>
        </td>
        <td class="aside when">
          <time
            v-if="lab.editedAt !== null"
            :datetime="lab.editedAt"
            :title="new Date(lab.editedAt).toLocaleString()"
          >{{ howLongAgo(new Date(lab.editedAt), now) }}</time>
          <template v-else>none yet</template>
        </td>
        <td class="actions">
          <button
            type="button"
            class="icon-button fa-solid fa-ellipsis-vertical"
            :title="`Actions for ${lab.name}`"
            :aria-label="`Actions for ${lab.name}`"
            aria-haspopup="menu"
            :aria-expanded="menuFor === lab.id"
            @mousedown.stop
            @click.stop="emit('menu', lab, $event)"
          ></button>
        </td>
      </tr>
    </tbody>
  </table>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped src="../shared/table.css"></style>
<style scoped>
.starter {
  width: 28%;
  overflow-wrap: anywhere;
}

.groups {
  width: 4rem;
}

.lab-link {
  width: 6rem;
}

/* The lab's own page says these as well. */
@media (max-width: 50rem) {
  .starter,
  .when {
    display: none;
  }
}

@media (max-width: 40rem) {
  .groups {
    width: 3.5rem;
  }

  .lab-link {
    width: 4.5rem;
  }
}
</style>
