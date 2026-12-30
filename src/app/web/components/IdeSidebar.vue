<script setup lang="ts">
import { computed, nextTick, ref, watch } from 'vue'
import type { FileEntry } from '../../../fs/fs'
import DrawerRow from './DrawerRow.vue'
import FolderContents from './FolderContents.vue'
import PopupMenu from './PopupMenu.vue'
import type { MenuItem } from '../menu'
import { useDrawerDrag } from '../composables/use-drawer-drag'
import { useFileSearch } from '../composables/use-file-search'
import { allModalsAnswered } from '../composables/use-modals'
import type { FileMatch } from '../file-search'
import { setFoldersOpen } from '../project-prefs'
import { foldersAround, placesFor, treeOf, type DrawerItem } from '../folders'

const props = defineProps<{
  files?: FileEntry[]
  /** The full names of the folders, those without files included. */
  folders?: string[]
  /** Whether the files are changing, so that what is shown may not be there. */
  isBusy?: boolean
  /** Whether the project is only for looking at. */
  isViewOnly?: boolean
  /** Whether the files are gone once this page is (#915). */
  isInMemory?: boolean
  /** Whether the files are only in this browser, rather than on a server. */
  isInBrowser?: boolean
  currentFile?: string | null
  /** Whether this deployment has a file server at all; hides the account block. */
  hasServer?: boolean
  /** Whether that server offers a way to sign in (false for the dev stub). */
  canSignIn?: boolean
  /** Whose files are being edited, or null when they are this browser's own. */
  signedInAs?: string | null
  /** Whether the server is answering. */
  connection?: 'online' | 'offline'
  /** The open file, if it has changes that could not be saved. */
  unsavedFile?: string
  /** Anything else to know about the connection. */
  notice?: string
  signIn?: () => void
  signOut?: () => void
  /** Makes a file or a folder, in `folder` if one is named. */
  create?: (folder?: string) => void
  createFolder?: (folder?: string) => void
  /** Asks for a file to upload; the app owns the picker (see IdeApp). */
  upload?: (folder?: string) => void
  archive?: () => void
  /**
   * Moves a file or a folder to another folder. This and the next two, and `rename`,
   * return the new name, if there is one.
   */
  move?: (item: DrawerItem) => Promise<string | undefined>
  /** Moves a file that was dropped on `folder`. */
  moveDrop?: (filename: string, folder: string) => Promise<string | undefined>
  renameFolder?: (folder: string) => Promise<string | undefined>
  deleteFolder?: (folder: string) => Promise<void>
  /** The file operations, each naming the file it acts on. */
  rename?: (filename: string) => Promise<string | undefined>
  duplicate?: (filename: string) => void
  /** Only where there are other projects. */
  copyToProject?: (filename: string) => void
  /** Only where files are shared by themselves, out of Scratch. */
  shareFile?: (filename: string) => void
  deleteFile?: (filename: string) => Promise<void>
  download?: (filename: string) => void
  /** Opens the history browser, on `filename` if one is named. */
  history?: (filename?: string) => void
  /** Opens a file, at the first place it has the text `find` if one is given. */
  selectFile?: (filename: string, find?: string) => void
  /** Reads a file for the search, as it is in the editor if it is open. */
  readFile?: (filename: string) => Promise<string>
  /** Uploads files that were dropped on `folder`. */
  fileDrop?: (files: readonly File[], folder: string) => Promise<void>
}>()

const {
  text: searchText,
  active: isSearching,
  matches,
  reading,
  unread,
  refresh: refreshSearch,
  clear: clearSearch,
} = useFileSearch({
  files: () => props.files ?? [],
  openFile: () => props.currentFile,
  readFile: (filename) =>
    props.readFile?.(filename) ?? Promise.reject(new Error('Cannot read files')),
})
const searchField = ref<HTMLInputElement | null>(null)

/** What a search has found, for the line under the field. */
const searchStatus = computed(() => {
  if (!isSearching.value) return ''
  // Not a count that grows as files arrive, each of which would be read out.
  if (reading.value) return 'Searching…'
  const found = matches.value.length
  if (found === 0) return 'No files match.'
  const total = props.files?.length ?? 0
  return `${found.toString()} of ${total.toString()} ${total === 1 ? 'file' : 'files'}`
})

function handleClearSearch() {
  clearSearch()
  searchField.value?.focus()
}

/** Opens a file, at the line the search found in it if there is one. */
function openFile({ file, line }: FileMatch) {
  props.selectFile?.(file.name, line && searchText.value)
  // The open file is not loaded again, so its line may have been edited away.
  if (file.name === props.currentFile) refreshSearch(file.name)
}

const tree = computed(() => treeOf(props.files ?? [], props.folders ?? []))

// A file that is opened some other way, or moved, should not stay out of sight.
watch(
  () => props.currentFile,
  (filename) => {
    if (filename != null) setFoldersOpen(foldersAround(filename), true)
  },
  { immediate: true },
)

const root = ref<HTMLElement | null>(null)
const createButton = ref<HTMLButtonElement | null>(null)

/** The button of each row in the drawer that has its name. */
function nameButtons(): HTMLElement[] {
  return [...root.value?.querySelectorAll<HTMLElement>('.file-name') ?? []]
}

/**
 * Does something to `item`, from its menu or by dragging it. If its row then goes, and
 * the focus with it, the focus is put on its new row, or else on the nearest one that is
 * left (#898).
 * @param action returns the new name of `item`, if it has one
 */
async function keepingFocus(
  item: DrawerItem,
  action: () => Promise<string | undefined> | Promise<void> | undefined,
  options?: FocusOptions,
): Promise<void> {
  const before = nameButtons().map((row) => row.title)
  const index = before.indexOf(item.name)
  const nearest = [...before.slice(index), ...before.slice(0, index).reverse()]

  const to = (await action()) ?? undefined
  // A message gives the focus back when it closes, but not to a row that is gone.
  await allModalsAnswered()
  await nextTick()
  if (document.activeElement !== document.body) return
  const rows = new Map(nameButtons().map((row) => [row.title, row]))
  const wanted = to === undefined ? nearest : [to, ...foldersAround(to), ...nearest]
  const name = wanted.find((n) => rows.has(n))
  const target = name === undefined ? createButton.value : rows.get(name)
  target?.focus(options)
}

const { dropFolder, onDragStart, onDragOver, onDragLeave, onDrop, onDragEnd } =
  useDrawerDrag({
    folders: () => props.folders ?? [],
    isBusy: () => props.isBusy || props.isViewOnly,
    moveFile: (name, folder) => {
      // Someone who sorts files wants to see the next one, not where this one went.
      void keepingFocus(
        { kind: 'file', name },
        () => props.moveDrop?.(name, folder),
        { preventScroll: true },
      )
    },
    upload: (files, folder) => {
      void props.fileDrop?.(files, folder)
    },
  })

// What has its menu open, and where to draw that.
const menuFor = ref<DrawerItem | null>(null)
const menuPos = ref({ x: 0, y: 0 })

/** @returns `item`, which changes the project, and is not for those who only look at it */
function changing(item: MenuItem): MenuItem {
  return props.isViewOnly ? { ...item, disabled: true } : item
}

const menuItems = computed<MenuItem[]>(() => {
  if (menuFor.value === null) return []
  const item = menuFor.value
  const move = changing({
    label: 'Move to…',
    disabled: placesFor(item, props.folders ?? []).length === 0,
    run: () => keepingFocus(item, () => props.move?.(item)),
  })
  if (item.kind === 'folder') {
    const folder = item.name
    return [
      changing({ label: 'New File…', run: () => props.create?.(folder) }),
      changing({ label: 'New Folder…', run: () => props.createFolder?.(folder) }),
      changing({ label: 'Upload File…', run: () => props.upload?.(folder) }),
      { separator: true },
      changing({
        label: 'Rename…',
        run: () => keepingFocus(item, () => props.renameFolder?.(folder)),
      }),
      move,
      { separator: true },
      changing({
        label: 'Delete',
        danger: true,
        run: () => keepingFocus(item, () => props.deleteFolder?.(folder)),
      }),
    ]
  }
  const filename = item.name
  const { copyToProject } = props
  return [
    changing({
      label: 'Rename…',
      run: () => keepingFocus(item, () => props.rename?.(filename)),
    }),
    move,
    changing({ label: 'Duplicate…', run: () => props.duplicate?.(filename) }),
    ...(copyToProject === undefined
      ? []
      : [{ label: 'Copy to Project…', run: () => { copyToProject(filename) } }]),
    ...(props.shareFile === undefined
      ? []
      : [{ label: 'Share…', run: () => props.shareFile?.(filename) }]),
    { label: 'Download', run: () => props.download?.(filename) },
    changing({ label: 'History…', run: () => props.history?.(filename) }),
    { separator: true },
    changing({
      label: 'Delete',
      danger: true,
      run: () => keepingFocus(item, () => props.deleteFile?.(filename)),
    }),
  ]
})

/**
 * Toggles the menu below the ⋯ button, so it points at what it acts on
 * rather than at wherever the pointer happened to be. The button swallows its
 * own mousedown, which is what the menu closes on -- otherwise a second click
 * on the same button would close and immediately reopen it.
 */
function toggleMenu(item: DrawerItem, event: MouseEvent) {
  if (menuFor.value?.kind === item.kind && menuFor.value.name === item.name) {
    menuFor.value = null
    return
  }
  const rect = (event.currentTarget as HTMLElement).getBoundingClientRect()
  menuPos.value = { x: rect.left, y: rect.bottom + 2 }
  menuFor.value = item
}
</script>

<template>
  <div
    ref="root"
    class="ide-sidebar"
    :class="{ 'drag-over': dropFolder === '' }"
    @dragstart="(event) => { menuFor = null; onDragStart(event) }"
    @dragover="onDragOver"
    @dragleave="onDragLeave"
    @drop="onDrop"
    @dragend="onDragEnd"
  >
    <!-- Above the file buttons rather than in the status bar: the server is the
         difference between files that survive this browser and files that do
         not, which is worth seeing before you start rather than after. -->
    <div v-if="hasServer" class="sidebar-account">
      <div class="account-line">
        <span
          class="status-dot"
          :class="connection ?? 'online'"
          aria-hidden="true"
        ></span>
        <span class="account-who" :title="signedInAs ?? undefined">
          {{
            canSignIn ? (signedInAs ?? 'Not signed in') : 'Development server'
          }}
        </span>
      </div>
      <button
        v-if="canSignIn && signedInAs"
        type="button"
        class="account-action"
        @click="signOut?.()"
      >
        Sign out
      </button>
      <button
        v-else-if="canSignIn"
        type="button"
        class="account-action"
        @click="signIn?.()"
      >
        Sign in to save your files
      </button>
      <p v-if="connection === 'offline'" class="account-offline" role="status">
        {{
          signedInAs
            ? 'Offline — your changes are kept in this browser.'
            : 'Offline — the server cannot be reached.'
        }}
      </p>
    </div>
    <p v-if="unsavedFile !== undefined" class="sidebar-problem" role="status">
      {{ unsavedFile }} is not saved. Your changes are only in this browser.
    </p>
    <p v-if="notice !== undefined" class="sidebar-problem" role="status">{{ notice }}</p>
    <!-- Only the operations that are about the drawer as a whole. Anything
         about one file or folder lives in its own menu, below. -->
    <div class="sidebar-actions">
      <button
        ref="createButton"
        type="button"
        class="icon-button fa-solid fa-file"
        title="Create file"
        aria-label="Create file"
        :disabled="isViewOnly"
        @click="create?.()"
      ></button>
      <button
        type="button"
        class="icon-button fa-solid fa-folder-plus"
        title="Create folder"
        aria-label="Create folder"
        :disabled="isViewOnly"
        @click="createFolder?.()"
      ></button>
      <button
        type="button"
        class="icon-button fa-solid fa-upload"
        title="Upload file"
        aria-label="Upload file"
        :disabled="isViewOnly"
        @click="upload?.()"
      ></button>
      <button
        type="button"
        class="icon-button fa-solid fa-file-zipper"
        title="Download all files as a zip archive"
        aria-label="Download all files as a zip archive"
        :disabled="!props.files?.length"
        @click="archive?.()"
      ></button>
      <!-- Stays here as well as in each file's menu: a deleted file has no row
           to open a menu on, and recovering one is what this is for. -->
      <button
        type="button"
        class="icon-button fa-solid fa-clock-rotate-left"
        title="File history"
        aria-label="File history"
        :disabled="isViewOnly"
        @click="history?.()"
      ></button>
    </div>
    <div class="sidebar-search" role="search">
      <div class="search-box">
        <input
          ref="searchField"
          v-model="searchText"
          type="search"
          class="text-input search-field"
          aria-label="Search files"
          @focus="refreshSearch()"
          @keydown.esc="clearSearch"
        />
        <span
          v-if="searchText === ''"
          class="search-icon fa-solid fa-magnifying-glass"
          aria-hidden="true"
        ></span>
        <button
          v-else
          type="button"
          class="search-clear fa-solid fa-xmark"
          title="Clear search"
          aria-label="Clear search"
          @click="handleClearSearch"
        ></button>
      </div>
      <!-- Always here, so that a screen reader reads out what appears in it. -->
      <div class="search-status" role="status">
        <div v-if="searchStatus !== ''">{{ searchStatus }}</div>
        <div v-if="unread > 0">
          {{
            unread === 1
              ? '1 file could not be read, so only its name was searched.'
              : `${unread} files could not be read, so only their names were searched.`
          }}
        </div>
      </div>
    </div>
    <div :class="{ 'sidebar-notice': isInMemory }">
      <!-- Always here, as above. The button is not in it, or it would be read out too. -->
      <div role="status">
        <template v-if="isInMemory">
          Your files are only in this page. They are gone once you close or reload it.
        </template>
      </div>
      <button
        v-if="isInMemory && files?.length"
        type="button"
        class="account-action"
        @click="archive?.()"
      >
        Download all files
      </button>
    </div>
    <div class="file-drawer" :inert="isBusy" :aria-busy="isBusy">
      <FolderContents
        v-if="!isSearching"
        :folder="tree"
        :current-file="props.currentFile"
        :menu-item="menuFor"
        :drop-folder="dropFolder"
        @select="(file) => props.selectFile?.(file.name)"
        @menu="toggleMenu"
      />
      <!-- What a search finds is in one list, so with the folders in the names. -->
      <template v-else>
        <DrawerRow
          v-for="{ file, line } in matches"
          :key="file.name"
          :name="file.name"
          :label="
            line === undefined
              ? `Open ${file.name}`
              : `Open ${file.name} at line ${line.number}: ${line.before}${line.found}${line.after}`
          "
          :selected="file.name === props.currentFile"
          :is-menu-open="menuFor?.kind === 'file' && menuFor.name === file.name"
          @pick="openFile({ file, line })"
          @menu="(event) => { toggleMenu({ kind: 'file', name: file.name }, event) }"
        >
          {{ file.name }}
          <span v-if="line !== undefined" class="file-line">
            <span class="file-line-number">{{ line.number }}</span>
            <code
              >{{ line.before }}<mark>{{ line.found }}</mark
              >{{ line.after }}</code
            >
          </span>
        </DrawerRow>
      </template>
    </div>
    <!-- Someone who uses several computers would look for them on the others. -->
    <div v-if="isInBrowser" class="sidebar-kept">
      Your files are saved only in this browser, on this computer.
      <button v-if="files?.length" type="button" class="account-action" @click="archive?.()">
        Download all files
      </button>
    </div>
    <PopupMenu
      v-if="menuFor !== null"
      :x="menuPos.x"
      :y="menuPos.y"
      :items="menuItems"
      @close="menuFor = null"
    />
  </div>
</template>

<style scoped>
.ide-sidebar {
  display: flex;
  flex-direction: column;
  flex: 1;
  height: 100%;
  background: var(--surface-sidebar);
}

.ide-sidebar.drag-over {
  opacity: 0.5;
  background: var(--surface-hover);
  transition:
    opacity 0.2s ease,
    background 0.2s ease;
}

.sidebar-account {
  padding: var(--space-sm) var(--space-md);
  border-bottom: 1px solid var(--border);
  font-size: var(--text-sm);
  text-align: center;
}

.account-line {
  display: flex;
  align-items: center;
  justify-content: center;
  gap: 0.4em;
  /* The address can be long and the drawer is narrow; truncate rather than
     stretch the sidebar or wrap into two lines. */
  min-width: 0;
}

.account-who {
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.status-dot {
  flex-shrink: 0;
  width: 0.55em;
  height: 0.55em;
  border-radius: 50%;
  background: var(--accent);
}

.status-dot.offline {
  background: var(--danger);
}

.account-action {
  border-radius: var(--radius-sm);
  margin-top: 0.15em;
  border: none;
  background: none;
  padding: 0;
  font: inherit;
  color: var(--link);
  text-decoration: underline;
  cursor: pointer;
}

.account-offline {
  margin: 0.25em 0 0;
  font-size: 0.9em;
  opacity: 0.8;
}

/* The color is beside the text, which would be hard to read in it when dark. */
.sidebar-problem {
  margin: var(--space-xs) var(--space-md);
  padding-left: var(--space-xs);
  border-left: 3px solid var(--danger);
  font-size: 0.9em;
  overflow-wrap: anywhere;
}

.sidebar-notice {
  padding: var(--space-xs) var(--space-md);
  border-bottom: 1px solid var(--border);
  font-size: var(--text-sm);
}

.sidebar-kept {
  padding: var(--space-sm) var(--space-md);
  border-top: 1px solid var(--border);
  font-size: var(--text-sm);
}

.sidebar-actions {
  padding: var(--space-xs) var(--space-md);
  display: flex;
  align-items: center;
  gap: var(--space-2xs);
  border-bottom: 1px solid var(--border);
}

.sidebar-search {
  padding: var(--space-xs) var(--space-md);
  border-bottom: 1px solid var(--border);
}

.search-box {
  position: relative;
}

/* The space on the right is for the icon, or the button that replaces it. */
.search-field {
  box-sizing: border-box;
  width: 100%;
  padding-right: 2em;
}

/* Some browsers draw a clear button of their own; ours is in all of them. */
.search-field::-webkit-search-cancel-button {
  display: none;
}

.search-icon,
.search-clear {
  position: absolute;
  inset: 0 0 0 auto;
  display: flex;
  align-items: center;
  justify-content: center;
  width: 2em;
  font-size: var(--text-md);
  color: inherit;
  opacity: 0.7;
}

.search-icon {
  pointer-events: none;
}

.search-clear {
  border: none;
  background: none;
  padding: 0;
  cursor: pointer;
  border-radius: var(--radius-sm);
}

.search-clear:hover {
  opacity: 1;
}

.search-status {
  font-size: var(--text-sm);
  opacity: 0.85;
}

.search-status > :first-child {
  margin-top: var(--space-2xs);
}

.file-drawer {
  display: flex;
  flex-direction: column;
  gap: 1px;
  padding: var(--space-xs);
  flex: 1;
  overflow-x: hidden;
  /* `auto`, not `scroll`: a permanent gutter is a real cost in a narrow
     column that is usually short enough not to need one. */
  overflow-y: auto;
}

/* Only if it takes a while, since most folders are done in no time. */
.file-drawer[inert] {
  opacity: 0.5;
  transition: opacity 0.2s 0.3s;
}

/* The line a search found, under the name of the file it is in. */
.file-line {
  display: block;
  overflow: hidden;
  text-overflow: ellipsis;
  font-size: var(--text-xs);
  font-weight: normal;
  opacity: 0.85;
}

.file-line-number {
  margin-right: var(--space-sm);
  opacity: 0.8;
}

.file-line mark {
  color: inherit;
  background: color-mix(in srgb, var(--brand) 30%, transparent);
  border-radius: 2px;
}
</style>
