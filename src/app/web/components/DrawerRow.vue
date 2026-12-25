<script setup lang="ts">
/**
 * A row of the file drawer: a file, or a folder that opens and closes, with a ⋯
 * for its menu.
 */
const props = withDefaults(
  defineProps<{
    /** Its full name. */
    name: string
    /** What a screen reader calls the row. */
    label: string
    selected?: boolean
    /** Whether a folder is open; leave it out for a file. */
    expanded?: boolean
    isMenuOpen?: boolean
  }>(),
  { expanded: undefined },
)

const emit = defineEmits<{
  pick: []
  menu: [event: MouseEvent]
}>()
</script>

<template>
  <div class="file" :class="{ selected, folder: expanded !== undefined }">
    <!-- The name and the ⋯ are each their own button rather than one
         clickable row holding another button, which no screen reader
         makes sense of. -->
    <button
      type="button"
      class="file-name"
      :title="props.name"
      :aria-label="label"
      :aria-expanded="expanded"
      @click="emit('pick')"
    >
      <span
        v-if="expanded !== undefined"
        class="folder-arrow fa-solid"
        :class="expanded ? 'fa-chevron-down' : 'fa-chevron-right'"
        aria-hidden="true"
      ></span>
      <slot />
    </button>
    <button
      class="file-menu-button fa-solid fa-ellipsis-vertical"
      :class="{ open: isMenuOpen }"
      type="button"
      :title="`Actions for ${props.name}`"
      :aria-label="`Actions for ${props.name}`"
      aria-haspopup="menu"
      :aria-expanded="isMenuOpen"
      @mousedown.stop
      @click.stop="emit('menu', $event)"
    ></button>
  </div>
</template>

<style scoped>
.file {
  display: flex;
  align-items: center;
  border-radius: var(--radius-md);
  /* Reserved so the selected row's rule does not shift the name sideways. */
  box-shadow: inset 2px 0 0 transparent;
}

.file:hover:not(.selected) {
  background: var(--surface-hover);
}

/* A tint and a rule rather than a saturated fill. The full-bleed --accent bar
   made the open file the loudest thing on the screen and read as a banner. */
.file.selected {
  background: var(--selected-bg);
  color: var(--selected-fg);
  box-shadow: inset 2px 0 0 var(--brand);
}

/* Takes the whole row bar the ⋯, so clicking a file still means clicking
   anywhere along it. Long names truncate rather than pushing the ⋯ out. */
.file-name {
  flex: 1;
  min-width: 0;
  border: none;
  background: none;
  padding: var(--space-xs) var(--space-md);
  font: inherit;
  font-size: var(--text-md);
  color: inherit;
  text-align: left;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
  cursor: pointer;
  border-radius: var(--radius-md);
}

.file.selected .file-name {
  font-weight: 600;
}

/* Of the files, only the open one carries one, the way Overleaf does it: a column
   of ⋯ down every entry is noise, and the operations are about the file you are
   working on. A folder has no such state, so each has its own. `visibility` rather than `display` keeps the space reserved, so names
   don't shift as the selection moves -- and unlike `opacity` it also takes the
   hidden buttons out of the tab order and off the accessibility tree, which is
   what a control that isn't really there should do. */
.file-menu-button {
  flex-shrink: 0;
  visibility: hidden;
  border: none;
  background: none;
  padding: var(--space-xs) var(--space-sm);
  font-size: var(--text-md);
  line-height: 1;
  color: inherit;
  cursor: pointer;
  border-radius: var(--radius-sm);
}

.file.selected .file-menu-button,
.folder .file-menu-button {
  visibility: visible;
}

/* Tinted with the row's own text colour, since the row it sits on is the
   selected one rather than the plain sidebar. */
.file-menu-button:hover,
.file-menu-button.open {
  background: color-mix(in srgb, currentColor 18%, transparent);
}

/* A fixed width, so that the names do not move as a folder opens. */
.folder-arrow {
  width: 1.1em;
  margin-right: var(--space-xs);
  font-size: 0.7em;
  opacity: 0.8;
}
</style>
