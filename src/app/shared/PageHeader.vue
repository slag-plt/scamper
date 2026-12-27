<script setup lang="ts">
/** The top of a page beside the IDE: the way to the others, and who is signed in. */
import { computed } from 'vue'
import SignInModal from '../web/components/SignInModal.vue'
import { LABS_PAGE, PROJECTS_PAGE, YOUR_ACCOUNT } from '../web/page-project'
import NoticeBar from './NoticeBar.vue'
import ThemeToggle from './ThemeToggle.vue'
import type { Account } from './use-account'

const props = defineProps<{
  /** The page that this is on. */
  page: string
  /** Whether to lead to the labs, which only instructors have. */
  hasLabs: boolean
  account: Account
}>()

const appVersion = APP_VERSION

const pages = computed(() => [
  { name: 'Projects', address: PROJECTS_PAGE },
  ...(props.hasLabs ? [{ name: 'Labs', address: LABS_PAGE }] : []),
])
</script>

<template>
  <NoticeBar />
  <header class="header">
    <div class="header-left">
      <a href="index.html">Scamper</a> <span>({{ appVersion }})</span> ⋅
      <template v-for="{ name, address } in pages" :key="name">
        <span v-if="name === page">{{ name }}</span>
        <a v-else :href="address">{{ name }}</a> ⋅
      </template>
      <a href="docs.html">Docs</a>
    </div>
    <div class="header-right">
      <template v-if="account.user !== null">
        <a class="name" :href="YOUR_ACCOUNT" title="Your account">{{ account.user.name }}</a>
        <button type="button" class="link" @click="account.signOut">Sign out</button>
      </template>
      <button
        v-else-if="account.canSignIn"
        type="button"
        class="link"
        @click="account.askToSignIn()"
      >
        Sign in
      </button>
      <ThemeToggle />
    </div>
    <SignInModal
      v-if="account.session !== null"
      :open="account.isDialogOpen"
      :methods="account.session.methods"
      :busy="account.isBusy"
      :error="account.message"
      close-label="Not now"
      @password="account.signInWith"
      @close="account.closeDialog"
    />
  </header>
</template>

<style>
html,
body,
#app {
  width: 100%;
  min-height: 100%;
  margin: 0;
  padding: 0;
  font-family: var(--font-sans);
  font-size: 1em;
}
</style>

<style scoped src="./page.css"></style>
<style scoped>
.header {
  display: flex;
  flex-wrap: wrap;
  justify-content: space-between;
  gap: var(--space-md);
  padding: var(--space-md);
  background: var(--header-bg);
  color: var(--header-fg);
}

.header-left,
.header-right {
  display: flex;
  align-items: center;
  gap: var(--space-sm);
}

.header-right {
  min-width: 0;
}

/* People can choose a long one. */
.name {
  max-width: 20rem;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}
</style>
