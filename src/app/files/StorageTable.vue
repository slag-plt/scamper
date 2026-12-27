<script setup lang="ts">
import { formatSize } from '../shared/format-size'
import { describe, formatWhen } from './entries'
import type { StorageEntry } from './opfs-direct'

/** The files of one project on the rescue page, with what one can do with each. */
defineProps<{
  entries: StorageEntry[]
  /** Which project that is, as in " in lab 3", or '' if it need not be said. */
  place: string
  busy: boolean
}>()

const emit = defineEmits<{
  download: [entry: StorageEntry]
  rename: [entry: StorageEntry]
  delete: [entry: StorageEntry]
}>()
</script>

<template>
  <table class="entries">
    <thead>
      <tr>
        <th scope="col">Name</th>
        <th scope="col" class="numeric">Size</th>
        <th scope="col">Last changed</th>
        <th scope="col">Actions</th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="entry in entries" :key="entry.name">
        <td>
          <div class="name">{{ entry.name }}</div>
          <div class="description">{{ describe(entry) }}</div>
        </td>
        <td class="numeric">
          {{ entry.isDirectory ? '—' : formatSize(entry.size) }}
        </td>
        <td>{{ formatWhen(entry.lastModified) || '—' }}</td>
        <td>
          <div class="row-actions">
            <button
              v-if="!entry.isDirectory"
              type="button"
              class="icon-button fa-solid fa-download"
              :title="`Download ${entry.name}${place}`"
              :aria-label="`Download ${entry.name}${place}`"
              :disabled="busy"
              @click="emit('download', entry)"
            ></button>
            <button
              v-if="!entry.isDirectory"
              type="button"
              class="icon-button fa-solid fa-pen"
              :title="`Rename ${entry.name}${place}`"
              :aria-label="`Rename ${entry.name}${place}`"
              :disabled="busy"
              @click="emit('rename', entry)"
            ></button>
            <button
              type="button"
              class="icon-button fa-solid fa-trash"
              :title="`Delete ${entry.name}${place}`"
              :aria-label="`Delete ${entry.name}${place}`"
              :disabled="busy"
              @click="emit('delete', entry)"
            ></button>
          </div>
        </td>
      </tr>
    </tbody>
  </table>
</template>

<style scoped>
.entries {
  width: 100%;
  border-collapse: collapse;
  font-size: var(--text-md);
}

.entries th,
.entries td {
  padding: var(--space-md);
  text-align: left;
  border-bottom: 1px solid var(--border-muted);
  vertical-align: top;
}

.entries th {
  border-bottom: 1px solid var(--border);
}

.numeric {
  text-align: right;
  white-space: nowrap;
}

.name {
  font-family: var(--font-mono);
  overflow-wrap: anywhere;
}

.description {
  font-size: var(--text-xs);
  color: var(--syntax-comment);
}

.row-actions {
  display: flex;
  gap: var(--space-xs);
  justify-content: flex-end;
}
</style>
