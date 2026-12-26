<script setup lang="ts">
import { baseName, type FileEntry } from '../../../fs/fs'
import { openFolders, setFoldersOpen } from '../project-prefs'
import type { DrawerItem, Folder } from '../folders'
import DrawerRow from './DrawerRow.vue'

/** What is in a folder of the file drawer (#570): its folders, and then its files. */
const props = defineProps<{
  folder: Folder
  currentFile?: string | null
  /** What has its menu open. */
  menuItem: DrawerItem | null
  /** The folder that something is dragged over now. */
  dropFolder: string | null
}>()

const emit = defineEmits<{
  select: [file: FileEntry]
  menu: [item: DrawerItem, event: MouseEvent]
}>()

function hasMenuOpen(kind: DrawerItem['kind'], name: string): boolean {
  return props.menuItem?.kind === kind && props.menuItem.name === name
}
</script>

<template>
  <!-- The role is for Safari, which takes a list without bullets for none. -->
  <ul class="folder-contents" role="list">
    <!-- The attributes are for use-drawer-drag.ts. -->
    <li
      v-for="sub in folder.folders"
      :key="`${sub.name}/`"
      :data-folder="sub.name"
      :class="{ 'drop-target': sub.name === dropFolder }"
    >
      <DrawerRow
        :name="sub.name"
        :label="`Folder ${sub.name}`"
        :expanded="openFolders.has(sub.name)"
        :is-menu-open="hasMenuOpen('folder', sub.name)"
        @pick="setFoldersOpen([sub.name], !openFolders.has(sub.name))"
        @menu="(event) => emit('menu', { kind: 'folder', name: sub.name }, event)"
      >
        {{ baseName(sub.name) }}
      </DrawerRow>
      <FolderContents
        v-if="openFolders.has(sub.name)"
        class="nested"
        :folder="sub"
        :current-file="currentFile"
        :menu-item="menuItem"
        :drop-folder="dropFolder"
        @select="(file: FileEntry) => emit('select', file)"
        @menu="(item: DrawerItem, event: MouseEvent) => emit('menu', item, event)"
      />
    </li>
    <li
      v-for="file in folder.files"
      :key="file.name"
      :data-file="file.name"
      draggable="true"
    >
      <DrawerRow
        :name="file.name"
        :label="`Open ${file.name}`"
        :selected="file.name === currentFile"
        :is-menu-open="hasMenuOpen('file', file.name)"
        @pick="emit('select', file)"
        @menu="(event) => emit('menu', { kind: 'file', name: file.name }, event)"
      >
        {{ baseName(file.name) }}
      </DrawerRow>
    </li>
    <li
      v-if="folder.name !== '' && folder.folders.length + folder.files.length === 0"
      class="empty"
    >
      Empty
    </li>
  </ul>
</template>

<style scoped>
.folder-contents {
  display: flex;
  flex-direction: column;
  gap: 1px;
  margin: 0;
  padding: 0;
  list-style: none;
}

.nested {
  margin: 1px 0 0 var(--space-lg);
}

.drop-target {
  background: var(--surface-hover);
  border-radius: var(--radius-md);
  outline: 2px solid var(--brand);
  outline-offset: -2px;
}

.empty {
  padding: var(--space-xs) var(--space-md);
  font-size: var(--text-sm);
  opacity: 0.75;
}
</style>
