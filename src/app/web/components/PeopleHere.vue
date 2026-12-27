<script setup lang="ts">
import { computed } from 'vue'
import type { Person } from '../../../live/person'

/** Everyone else who has the open file open (#903), in the colors of their cursors. */
const props = defineProps<{ people: readonly Person[] }>()

/** How many to name. A whole class can have a file open. */
const MOST_NAMED = 3

const named = computed(() =>
  props.people.length <= MOST_NAMED ? props.people : props.people.slice(0, MOST_NAMED - 1))
const more = computed(() => props.people.slice(named.value.length))
const namesOfMore = computed(() => more.value.map(({ name }) => name).join(', '))
</script>

<template>
  <!-- The role is for Safari, which takes a list without bullets for none. -->
  <ul v-if="people.length > 0" class="people" role="list" aria-label="Also in this file">
    <li v-for="{ id, name, color } in named" :key="id" :style="{ background: color }" :title="name">
      {{ name }}
    </li>
    <li v-if="more.length > 0" class="more" :title="namesOfMore">
      <span aria-hidden="true">+{{ more.length }}</span>
      <!-- The class is from fontawesome.css. -->
      <span class="sr-only">{{ namesOfMore }}</span>
    </li>
  </ul>
</template>

<style scoped>
.people {
  display: flex;
  gap: var(--space-2xs);
  margin: 0;
  padding: 0;
  list-style: none;
}

li {
  max-width: 9em;
  padding: var(--space-2xs) var(--space-sm);
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
  font-size: var(--text-xs);
  color: white;
  border-radius: var(--radius-pill);
}

.more {
  color: inherit;
  border: 1px solid var(--border);
}

/* Only a dot in their color, or the names would cover the buttons beside them. */
@media (max-width: 60rem) {
  li:not(.more) {
    width: 0.9rem;
    height: 0.9rem;
    padding: 0;
    color: transparent;
  }
}

/* On a phone, not even that has room. Their cursors still have their names. */
@media (max-width: 30rem) {
  .people {
    display: none;
  }
}
</style>
