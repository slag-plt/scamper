<script setup lang="ts">
/**
 * What a student sees who follows the link of a lab (#904): what it is, who will see what
 * they do there, and the button that gives them a project of their own.
 */
import type { LabInvitation } from '../../fs/labs'
import { allInWords } from '../web/in-words'
import { ideWith } from '../web/page-project'

defineProps<{
  lab: LabInvitation
  /** Whether the server does not answer at the moment. */
  isAway: boolean
}>()

const emit = defineEmits<{ start: [] }>()
</script>

<template>
  <section class="lab" :aria-label="lab.name">
    <h2>{{ lab.name }}</h2>
    <p v-if="lab.instructors.length > 0">From {{ lab.instructors[0] }}.</p>

    <template v-if="lab.started">
      <p>You started this lab. Your project of it is called {{ lab.started.name }}.</p>
      <a class="action" :href="ideWith(lab.started.id)">Open</a>
      <template v-if="lab.joined">
        <p>
          You also work on it in a partner's project, which is called {{ lab.joined.name }}.
        </p>
        <a class="action" :href="ideWith(lab.joined.id)">Open the partner's</a>
      </template>
    </template>

    <template v-else>
      <template v-if="lab.joined">
        <p>You work on this lab in a partner's project, which is called {{ lab.joined.name }}.</p>
        <a class="action" :href="ideWith(lab.joined.id)">Open</a>
      </template>
      <p>
        Start gives you a project of your own with the lab's files.
        <template v-if="lab.instructors.length > 0">
          {{ allInWords(lab.instructors) }} can see it as you type, and can edit it.
        </template>
      </p>
      <p v-if="!lab.joined">
        With a partner: one of you starts, and shares the project with the other.
      </p>
      <button
        type="button"
        :class="lab.joined ? 'other' : 'action'"
        :aria-disabled="isAway"
        @click="isAway || emit('start')"
      >{{ lab.joined ? 'Start one of my own' : 'Start' }}</button>
    </template>
  </section>
</template>

<style scoped>
.lab {
  margin-bottom: var(--space-xl);
  padding: var(--space-lg) var(--space-xl);
  line-height: var(--leading-normal);
  border: 1px solid var(--accent);
  border-radius: var(--radius-md);
}

h2 {
  margin: 0;
  font-size: 1.2rem;
  overflow-wrap: anywhere;
}

p {
  margin-block: var(--space-md);
}

.action,
.other {
  display: inline-block;
  padding: var(--space-sm) var(--space-lg);
  font: inherit;
  text-decoration: none;
  border: 1px solid transparent;
  border-radius: var(--radius-md);
  cursor: pointer;
}

.action {
  font-weight: 600;
  color: var(--accent-fg);
  background: var(--accent);
}

.other {
  color: var(--fg);
  background: var(--surface);
  border-color: var(--border);
}

/* It keeps the focus, unlike one that is `disabled`. */
[aria-disabled='true'] {
  opacity: 0.6;
  cursor: default;
}
</style>
