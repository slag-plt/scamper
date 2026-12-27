<script setup lang="ts">
/** Accounts (#920), in the order of the column whose heading was clicked last. */
import { computed, ref } from 'vue'

import type { AccountEntry } from '../../fs/admin'
import { howLongAgo } from '../shared/how-long-ago'
import { rolesOf, sorted, type Column } from './account-list'

const props = defineProps<{
  accounts: AccountEntry[]
  /** When they were asked for, which the times are from. */
  now: Date
}>()

const HEADINGS: Record<Column, string> = {
  name: 'Name',
  email: 'Address',
  roles: 'Role',
  activeAt: 'Last active',
  files: 'Files',
}

const column = ref<Column>('name')
const isReversed = ref(false)
const rows = computed(() => sorted(props.accounts, column.value, isReversed.value))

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
      <tr v-for="account in rows" :key="account.id">
        <td class="name">
          {{ account.name }}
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
