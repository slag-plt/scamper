<script setup lang="ts">
/** The account of whoever is signed in (#920), at the end of the page. */
import { onMounted, ref } from 'vue'
import type { Account } from '../shared/use-account'
import type { useChanges } from '../shared/use-changes'
import type { SessionUser } from '../web/auth-client'
import ChangePasswordModal from '../web/components/ChangePasswordModal.vue'
import { modalPrompt } from '../web/composables/use-modals'
import { ACCOUNT_SECTION, isForAccount } from '../web/page-project'

const props = defineProps<{
  user: SessionUser
  account: Account
  /** Does something, and says how it went. */
  change: ReturnType<typeof useChanges>['change']
}>()

const section = ref<HTMLElement | null>(null)
const isChangingPassword = ref(false)

// By now the browser has given up on finding what the page's address leads to.
onMounted(() => {
  if (!isForAccount()) return
  section.value?.scrollIntoView()
  section.value?.focus({ preventScroll: true })
})

async function changeName() {
  const typed = await modalPrompt({
    title: 'Change your name',
    message: 'Enter the name that others see',
    defaultValue: props.user.name,
    confirmLabel: 'Change Name',
  })
  const name = typed?.trim()
  if (name === undefined || name === props.user.name) return
  await props.change(
    'Changing your name', () => props.account.rename(name), `Your name is ${name} now.`)
}

function signInAgain() {
  isChangingPassword.value = false
  props.account.askToSignInAgain()
}
</script>

<template>
  <section
    :id="ACCOUNT_SECTION"
    ref="section"
    class="account"
    tabindex="-1"
    aria-labelledby="account-title"
  >
    <h2 id="account-title">Your account</h2>
    <dl>
      <dt>Name</dt>
      <dd>
        {{ user.name }}
        <button type="button" class="link" @click="changeName">Change name…</button>
        <p class="aside">
          Shown to the people you share projects with and to your instructors in labs, and in
          File History.
        </p>
      </dd>
      <dt>Email</dt>
      <dd>
        {{ user.email }}
        <p class="aside">You sign in with it. If it has to change, ask an administrator.</p>
      </dd>
      <dt>Password</dt>
      <dd>
        <button type="button" class="link" @click="isChangingPassword = true">
          Change password…
        </button>
      </dd>
    </dl>
    <ChangePasswordModal
      v-if="isChangingPassword && account.session !== null"
      :client="account.session.client"
      :email="user.email"
      @close="isChangingPassword = false"
      @signed-out="signInAgain"
    />
  </section>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped>
.account {
  margin-top: var(--space-3xl);
  /* As far in as the tables, with room for the outline when it has the focus. */
  padding: var(--space-xl) var(--space-md);
  line-height: var(--leading-normal);
  border-top: 1px solid var(--border);
}

h2 {
  margin: 0 0 var(--space-lg);
  font-size: 1.2rem;
}

dl {
  display: grid;
  grid-template-columns: 6rem 1fr;
  gap: var(--space-lg);
  margin: 0;
}

dt {
  font-weight: 600;
}

dd {
  display: flex;
  flex-wrap: wrap;
  column-gap: var(--space-lg);
  margin: 0;
  overflow-wrap: anywhere;
}

dd p {
  flex-basis: 100%;
  margin: 0;
  font-size: var(--text-sm);
}
</style>
