<script setup lang="ts">
/** What the groups of a lab do (#904), as tiles that follow their edits, or as a list. */
import { computed, onUnmounted, ref, watch } from 'vue'

import type { Group } from '../../fs/labs'
import { openSocket } from '../web/live-document'
import { liveUrl } from '../web/live-files'
import GroupTable from './GroupTable.vue'
import { labView, setLabView } from './lab-view'
import LabPreview from './LabPreview.vue'
import LabTile from './LabTile.vue'
import { summaryOf } from './quiet'
import type { LabChannel } from './use-watched-file'

const props = defineProps<{
  labId: string
  labName: string
  groups: Group[]
  /** When they were asked for, which the times are from. */
  now: Date
  serverUrl: string
  /** Whether the server did not answer when it was last asked. */
  isAway: boolean
}>()

const emit = defineEmits<{
  /** The session has ended, by what the live channel says. */
  signedOut: []
}>()

/**
 * How many times in a row the server may answer the page while there is no live connection,
 * before the tiles go. Some networks let none through.
 */
const MAX_MISSES = 4

const isConnected = ref(false)
const misses = ref(0)
/** Whether the server edits no files live. */
const isOff = ref(false)

const socket = openSocket(
  liveUrl(props.serverUrl, { lab: props.labId }), () => { emit('signedOut') })
socket.on('status', ({ status }: { status: string }) => {
  isConnected.value = status === 'connected'
  if (isConnected.value) misses.value = 0
})
onUnmounted(() => { socket.destroy() })

const channel: LabChannel = {
  socket,
  serverUrl: props.serverUrl,
  onOff: () => { isOff.value = true },
}

// Each time that the page has asked for them.
watch(() => props.groups, () => { if (!isConnected.value) misses.value++ })

const noTiles = computed(() => {
  if (isOff.value) return 'This server does not edit files live at the moment, so there are no tiles.'
  if (misses.value < MAX_MISSES) return null
  return 'This network lets no live connection through, so there are no tiles.'
})

const summary = computed(() => summaryOf(props.groups, props.now))

/** The id of the group that one has a closer look at, if one does. */
const previewed = ref<string | null>(null)
const preview = computed(() => props.groups.find(({ id }) => id === previewed.value))
const open = ({ id }: Group) => { previewed.value = id }
</script>

<template>
  <div class="bar">
    <p class="summary" role="status">{{ summary }}</p>
    <div v-if="noTiles === null" class="views" role="group" aria-label="Show the groups as">
      <button type="button" :aria-pressed="labView === 'tiles'" @click="setLabView('tiles')">
        Tiles
      </button>
      <button type="button" :aria-pressed="labView === 'list'" @click="setLabView('list')">
        List
      </button>
    </div>
  </div>
  <p v-if="noTiles !== null" class="banner">
    {{ noTiles }} This list is up to date.
  </p>
  <GroupTable
    v-if="noTiles !== null || labView === 'list'"
    :groups="groups"
    :now="now"
    @open="open"
  />
  <ul v-else class="tiles" role="list" aria-label="Groups">
    <LabTile
      v-for="group in groups"
      :key="group.id"
      :group="group"
      :now="now"
      :channel="channel"
      :is-stale="isAway || !isConnected"
      @open="open(group)"
    />
  </ul>
  <LabPreview
    v-if="preview !== undefined"
    :key="preview.id"
    :lab-name="labName"
    :group="preview"
    :now="now"
    :channel="channel"
    :is-live="noTiles === null"
    :is-stale="isAway || (noTiles === null && !isConnected)"
    @close="previewed = null"
  />
</template>

<style scoped src="../shared/page.css"></style>
<style scoped>
.bar {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: var(--space-md);
  margin-bottom: var(--space-lg);
}

.summary {
  margin: 0;
}

.views {
  display: flex;
  margin-inline-start: auto;
}

.views button {
  padding: var(--space-xs) var(--space-lg);
  font: inherit;
  font-size: var(--text-md);
  color: var(--fg);
  background: var(--surface);
  border: 1px solid var(--border);
  cursor: pointer;
}

.views button:first-child {
  border-radius: var(--radius-md) 0 0 var(--radius-md);
}

.views button:last-child {
  border-inline-start: none;
  border-radius: 0 var(--radius-md) var(--radius-md) 0;
}

.views button[aria-pressed='true'] {
  font-weight: 600;
  color: var(--selected-fg);
  background: var(--selected-bg);
}

.tiles {
  display: grid;
  grid-template-columns: repeat(auto-fill, minmax(min(20rem, 100%), 1fr));
  gap: var(--space-lg);
  margin: 0;
  padding: 0;
  list-style: none;
}
</style>
