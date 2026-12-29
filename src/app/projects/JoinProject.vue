<script setup lang="ts">
/**
 * What someone sees who follows the link to a project of someone else's: whose it is, and
 * the button that has them join it. Without that, any website could have its visitors join
 * a project of its choice (#1007).
 */
import type { ProjectInvitation } from '../../fs/projects'

defineProps<{
  project: ProjectInvitation
  /** Whether the server does not answer at the moment. */
  isAway: boolean
}>()

const emit = defineEmits<{ join: [] }>()
</script>

<template>
  <section class="panel" :aria-label="project.name">
    <h2>{{ project.name }}</h2>
    <p>
      {{ project.owner }} shares this project with you.
      <template v-if="project.access === 'edit'">You can edit its files.</template>
      <template v-else>You can look at its files, but not change them.</template>
    </p>
    <p>If you join, it is in your list, and everyone who has it can see your name.</p>
    <button
      type="button"
      class="action"
      :aria-disabled="isAway"
      @click="isAway || emit('join')"
    >Join</button>
  </section>
</template>

<style scoped src="./link-panel.css"></style>
