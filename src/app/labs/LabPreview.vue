<script setup lang="ts">
/** Looks at what a group of a lab does, without them knowing (#904). */
import { computed, watch } from 'vue'

import { projectUrl } from '../../fs'
import type { Group } from '../../fs/labs'
import ServerFileSystem from '../../fs/server'
import { howLongAgo } from '../shared/how-long-ago'
import PreviewedFiles from '../shared/PreviewedFiles.vue'
import { usePreviewedFile } from '../shared/use-previewed-file'
import AppModal from '../web/components/AppModal.vue'
import PeopleHere from '../web/components/PeopleHere.vue'
import { ideWith } from '../web/page-project'
import { addressesOf, peopleOf } from './quiet'
import { watchFile, type LabChannel } from './use-watched-file'

const props = defineProps<{
  labName: string
  group: Group
  /** When it was asked for, which the time of the last edit is from. */
  now: Date
  channel: LabChannel
  /** Whether files can be watched, rather than looked at as they are saved. */
  isLive: boolean
  /** Whether what it shows may be out of date. */
  isStale: boolean
}>()

const emit = defineEmits<{ close: [] }>()

const { names, chosen, file, note, choose, look } = usePreviewedFile({
  files: () => ServerFileSystem.create(projectUrl(props.channel.serverUrl, props.group)),
  first: () => props.group.file,
  ifNotText: 'Open to Edit shows what it is.',
  isLive: () => props.isLive,
  follow: (name, signal) => watchFile(props.channel, props.group.id, name, signal),
})
// Whenever the page has asked for the groups, which also tries again what has failed.
watch([() => props.group, () => props.isLive], () => { look().catch(() => undefined) },
  { immediate: true })

const lastEdit = computed(() => {
  if (props.isStale) return 'Not up to date. Scamper keeps trying.'
  const { editedAt } = props.group
  return editedAt === null
    ? 'No edits yet'
    : `Last edit ${howLongAgo(new Date(editedAt), props.now)}`
})
</script>

<template>
  <AppModal open wide :title="`${peopleOf(group)} · ${labName}`" @dismiss="emit('close')">
    <p class="addresses">{{ addressesOf(group) }}</p>
    <div class="about">
      <span>{{ lastEdit }}</span>
      <PeopleHere :people="file?.people.value ?? []" />
    </div>
    <!-- The focus begins there, and not on Open to Edit, as it would in Firefox. Pressing
      Enter twice on a tile would have the group see who looks then. -->
    <PreviewedFiles
      class="panes"
      has-focus
      :names="names"
      :chosen="chosen"
      :file="file"
      :note="note"
      :place="group.place"
      @choose="choose"
    />
    <p class="explain">
      They are not told that you are looking. If you open it to edit, whoever has the same
      file open sees your name.
    </p>

    <template #footer>
      <a
        class="modal-button modal-button--primary"
        :href="ideWith(group.id, chosen)"
        target="_blank"
      >Open to Edit</a>
      <button type="button" class="modal-button" @click="emit('close')">Close</button>
    </template>
  </AppModal>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped>
.addresses {
  margin: 0;
  font-size: var(--text-md);
  overflow-wrap: anywhere;
}

.about {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: var(--space-md);
  min-height: 1.5rem;
  font-size: var(--text-md);
}

.panes {
  width: min(70rem, 78vw);
  height: min(34rem, 60vh);
}

a.modal-button {
  text-decoration: none;
}

/* Leaves room for the addresses, which take several lines there. */
@media (max-width: 40rem) {
  .panes {
    height: 45vh;
  }
}
</style>
