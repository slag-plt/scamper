<script setup lang="ts">
/** What a group of a lab does at the moment (#904): who they are, and what they edit. */
import { computed } from 'vue'

import type { Group } from '../../fs/labs'
import { howLongAgo } from '../shared/how-long-ago'
import { isQuiet } from './quiet'
import { useWatchedFile, type LabChannel } from './use-watched-file'
import WatchedText from './WatchedText.vue'

const props = defineProps<{
  group: Group
  /** When it was asked for, which the time of the last edit is from. */
  now: Date
  channel: LabChannel
  /** Whether what it shows may be out of date. */
  isStale: boolean
}>()

const { file, note } = useWatchedFile(() => props.group, props.channel)

const name = computed(() => file.value?.name.value ?? '')
const isHere = (id: string) => file.value?.here.value.has(id) === true
</script>

<template>
  <li
    class="tile"
    :class="{ quiet: isQuiet(group, now), stale: isStale || file?.isOver.value }"
  >
    <div class="heading">
      <h2>
        <template v-for="(person, i) in group.people" :key="person.id">
          <template v-if="i > 0">, </template>
          <span class="person">{{ person.name }} <span
            class="dot"
            :class="{ 'dot--here': isHere(person.id) }"
            role="img"
            :aria-label="isHere(person.id) ? 'has this file open' : 'does not have this file open'"
            :title="isHere(person.id) ? 'Has this file open' : 'Does not have this file open'"
          ></span></span>
        </template>
      </h2>
      <span class="file">{{ name }}</span>
      <span class="when">
        <template v-if="isQuiet(group, now)">Quiet · </template>
        <time
          v-if="group.editedAt !== null"
          :datetime="group.editedAt"
          :title="new Date(group.editedAt).toLocaleString()"
        >{{ howLongAgo(new Date(group.editedAt), now) }}</time>
        <template v-else>no edits yet</template>
      </span>
    </div>
    <!-- Another one if the file was opened again, or has another name, and so maybe another
      language. -->
    <WatchedText
      v-if="file !== null"
      :key="`${file.text.doc?.guid} ${name}`"
      class="text"
      :file="file"
      :place="group.place"
    />
    <p v-else class="text note">{{ note }}</p>
  </li>
</template>

<style scoped>
.tile {
  display: flex;
  flex-direction: column;
  min-width: 0;
  overflow: hidden;
  background: var(--surface);
  border: 1px solid var(--border);
  border-radius: var(--radius-md);
}

.quiet {
  border-color: var(--danger);
  border-inline-start-width: 4px;
}

.heading {
  display: flex;
  flex-wrap: wrap;
  align-items: baseline;
  gap: 0 var(--space-md);
  padding: var(--space-sm) var(--space-md);
  font-size: var(--text-sm);
  background: var(--surface-muted);
  border-bottom: 1px solid var(--border-muted);
}

h2 {
  margin: 0;
  font-size: var(--text-md);
}

.person {
  white-space: nowrap;
}

.dot {
  display: inline-block;
  width: 0.5em;
  height: 0.5em;
  border: 1.5px solid var(--brand);
  border-radius: 50%;
}

.dot--here {
  background: var(--brand);
}

.file {
  overflow-wrap: anywhere;
}

.when {
  margin-inline-start: auto;
  white-space: nowrap;
}

.text {
  height: 11rem;
  font-size: var(--text-xs);
}

.note {
  margin: 0;
  padding: var(--space-md);
  font-size: var(--text-sm);
  color: var(--syntax-comment);
}

.stale .text:not(.note) {
  filter: grayscale(1);
  opacity: 0.6;
}
</style>
