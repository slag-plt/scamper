<script setup lang="ts">
/** What a group of a lab does at the moment (#904): who they are, and what they edit. */
import { computed, ref } from 'vue'

import type { Group } from '../../fs/labs'
import { howLongAgo } from '../shared/how-long-ago'
import { isQuiet, peopleOf } from './quiet'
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

const emit = defineEmits<{ open: [] }>()

const { file, note } = useWatchedFile(() => props.group, props.channel)

const name = computed(() => file.value?.name.value ?? '')
const lastEdit = computed(() => {
  const { editedAt } = props.group
  return editedAt === null ? null : howLongAgo(new Date(editedAt), props.now)
})
/** What a screen reader calls the tile. */
const label = computed(() => [
  peopleOf(props.group),
  name.value,
  lastEdit.value === null ? 'no edits yet' : `last edit ${lastEdit.value}`,
].filter((part) => part !== '').join(', '))
const isHere = (id: string) => file.value?.people.value.some((each) => each.id === id) === true

const button = ref<HTMLButtonElement | null>(null)

function open() {
  // So that the focus is there again after the preview, also if this was a click.
  button.value?.focus()
  emit('open')
}
</script>

<template>
  <li
    class="tile"
    :class="{ quiet: isQuiet(group, now), stale: isStale || file?.isOver.value }"
    @click="open()"
  >
    <!-- For the keyboard, and the focus. Its click arrives at the tile, as any other does. -->
    <button ref="button" type="button" class="open" :aria-label="label"></button>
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
        >{{ lastEdit }}</time>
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
  position: relative;
  display: flex;
  flex-direction: column;
  min-width: 0;
  overflow: hidden;
  background: var(--surface);
  border: 1px solid var(--border);
  border-radius: var(--radius-md);
  cursor: pointer;
}

.tile:hover {
  box-shadow: var(--shadow-md);
}

/* Behind all else, but for its outline. */
.open {
  position: absolute;
  inset: 0;
  z-index: 1;
  background: none;
  border: none;
  border-radius: inherit;
  outline-offset: -2px;
  pointer-events: none;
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
  overflow-wrap: anywhere;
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
