<script setup lang="ts">
/**
 * Accounts (#920), which one sorts by clicking a heading. Several can be ticked, to do
 * something with all of them.
 */
import { computed } from 'vue'

import type { AccountEntry } from '../../fs/admin'
import { howLongAgo } from '../shared/how-long-ago'
import { adminPageWith } from '../web/page-project'
import { rolesOf, type Column } from './account-list'

const props = defineProps<{
  /** In order. */
  accounts: AccountEntry[]
  /** When they were asked for, which the times are from. */
  now: Date
}>()

/** Someone's page is about to open. */
const emit = defineEmits<{ open: [] }>()

const column = defineModel<Column>('column', { required: true })
const isReversed = defineModel<boolean>('isReversed', { required: true })
/** The ids of those that are ticked. */
const ticked = defineModel<string[]>('ticked', { required: true })

const HEADINGS: Record<Column, string> = {
  name: 'Name',
  email: 'Address',
  roles: 'Role',
  activeAt: 'Last active',
  files: 'Files',
}

/** Those that can be ticked, since here one does nothing like that to an administrator. */
const others = computed(() =>
  props.accounts.filter(({ isAdministrator }) => !isAdministrator).map(({ id }) => id))
const areAllTicked = computed(() =>
  others.value.length > 0 && others.value.every((id) => ticked.value.includes(id)))
const areSomeTicked = computed(() => others.value.some((id) => ticked.value.includes(id)))

/** Sorts by a column, or the other way round if it is sorted by that. */
function sortBy(wanted: Column) {
  isReversed.value = column.value === wanted && !isReversed.value
  column.value = wanted
}

const orderOf = (each: Column) => {
  if (each !== column.value) return undefined
  return isReversed.value ? 'descending' : 'ascending'
}
</script>

<template>
  <table>
    <thead>
      <tr>
        <th scope="col" class="tick">
          <input
            type="checkbox"
            aria-label="Select all"
            :checked="areAllTicked"
            :indeterminate="areSomeTicked && !areAllTicked"
            :disabled="others.length === 0"
            @change="ticked = areAllTicked ? [] : others"
          />
        </th>
        <th
          v-for="(heading, each) in HEADINGS"
          :key="each"
          scope="col"
          :class="each"
          :aria-sort="orderOf(each)"
        >
          <button type="button" class="sort" @click="sortBy(each)">
            {{ heading }}
            <span
              v-if="each === column"
              class="fa-solid"
              :class="isReversed ? 'fa-caret-down' : 'fa-caret-up'"
              aria-hidden="true"
            ></span>
          </button>
        </th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="account in accounts" :key="account.id">
        <td class="tick">
          <input
            v-if="!account.isAdministrator"
            v-model="ticked"
            type="checkbox"
            :value="account.id"
            :aria-label="`Select ${account.name}`"
          />
        </td>
        <td class="name">
          <a :href="adminPageWith(account.id)" @click="emit('open')">{{ account.name }}</a>
          <!-- Instead of its own column, where that has no room. -->
          <div class="aside role-below">{{ rolesOf(account) }}</div>
        </td>
        <td class="email">{{ account.email }}</td>
        <td class="aside roles">{{ rolesOf(account) }}</td>
        <td class="aside">
          <time
            v-if="account.activeAt !== null"
            :datetime="account.activeAt"
            :title="new Date(account.activeAt).toLocaleString()"
          >{{ howLongAgo(new Date(account.activeAt), now) }}</time>
          <template v-else>{{ account.isUnused ? 'never' : 'not known' }}</template>
        </td>
        <td class="aside files">{{ account.files }}</td>
      </tr>
    </tbody>
  </table>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped src="../shared/table.css"></style>
<style scoped>
.tick {
  width: 1.5rem;
  padding-inline-end: 0;
}

.sort {
  padding: 0;
  font: inherit;
  color: inherit;
  text-align: start;
  background: none;
  border: none;
  cursor: pointer;
}

.sort:hover {
  text-decoration: underline;
}

.email {
  width: 30%;
  overflow-wrap: anywhere;
}

.roles {
  width: 8rem;
}

.activeAt {
  width: 9rem;
}

.files {
  width: 5rem;
}

.name .role-below {
  display: none;
  margin: 0;
}

@media (max-width: 50rem) {
  .roles {
    display: none;
  }

  .name .role-below {
    display: block;
  }
}

@media (max-width: 40rem) {
  .files {
    display: none;
  }

  .activeAt {
    width: 5.5rem;
  }
}
</style>
