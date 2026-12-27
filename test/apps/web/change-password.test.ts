import { findByRole, fireEvent, getByLabelText, getByRole } from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { createAccount } from '../../../server/src/accounts'
import { createClient } from '../../../src/app/web/auth-client'
import ChangePasswordModal from '../../../src/app/web/components/ChangePasswordModal.vue'
import ModalHost from '../../../src/app/web/components/ModalHost.vue'
import { activeModal, dismissModal } from '../../../src/app/web/composables/use-modals'
import { memoryAuth, ORIGIN } from '../../server/memory-auth'

// Changing one's own password (#920), with the server's own sign-in at the other end.

const EMAIL = 'ada@example.edu'
const OLD = 'the-old-password'
const NEW = 'the-new-password'

let auth: ReturnType<typeof memoryAuth>['auth']
/** The cookies of the browser that the page is in, and of another one. */
let here: string
let there: string
/** What answers a request of the page instead of the server, by a part of its address. */
let instead: Partial<Record<string, () => Promise<Response>>>
let unmount: () => void

const ask = (path: string, cookie: string, init?: RequestInit) =>
  auth.handler(new Request(`${ORIGIN}/api/auth/${path}`, {
    ...init,
    headers: { 'Content-Type': 'application/json', Origin: ORIGIN, Cookie: cookie },
  }))

const signIn = (password: string) =>
  ask('sign-in/email', '', { method: 'POST', body: JSON.stringify({ email: EMAIL, password }) })

async function newSession() {
  const { headers } = await signIn(OLD)
  return headers.getSetCookie().map((each) => each.split(';')[0]).join('; ')
}

const isSignedIn = async (cookie: string) => (await (await ask('get-session', cookie)).json()) !== null

beforeEach(async () => {
  ({ auth } = memoryAuth())
  await createAccount(auth, EMAIL, 'Ada', OLD)
  here = await newSession()
  there = await newSession()
  instead = {}
  vi.stubGlobal('fetch', async (input: string | URL, init?: RequestInit) => {
    const path = String(input).split('/api/auth/')[1]
    const response = await (instead[path]?.() ?? ask(path, here, init))
    // As the browser takes them.
    for (const each of response.headers.getSetCookie()) here = each.split(';')[0]
    return response
  })
  const page = mount({
    components: { ChangePasswordModal, ModalHost },
    data: () => ({ isOpen: true, client: createClient(`${ORIGIN}/api/v1`), email: EMAIL }),
    template: `
      <ChangePasswordModal v-if="isOpen" :client="client" :email="email" @close="isOpen = false" />
      <ModalHost />`,
  }, { attachTo: document.body })
  unmount = () => { page.unmount() }
})

afterEach(() => {
  while (activeModal.value !== null) dismissModal()
  unmount()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
})

const dialog = () => getByRole(document.body, 'dialog', { name: 'Change your password' })
const field = (label: RegExp) => getByLabelText<HTMLInputElement>(dialog(), label)

function submit(current: string, chosen: string, again = chosen) {
  fireEvent.input(field(/^Current password/), { target: { value: current } })
  fireEvent.input(field(/^New password \(/), { target: { value: chosen } })
  fireEvent.input(field(/^New password again/), { target: { value: again } })
  getByRole(dialog(), 'button', { name: 'Change Password' }).click()
}

test('the new one counts from then on, and only this browser stays signed in', async () => {
  const before = here
  submit(OLD, NEW)
  const done = await findByRole(document.body, 'dialog', { name: 'Your password is changed' })
  expect(done.textContent).toContain('signed out everywhere else')
  expect(document.body.textContent).not.toContain('Change your password')
  // The live connections go by the cookie, so it has to be the same one.
  expect([here, await isSignedIn(here), await isSignedIn(there)]).toEqual([before, true, false])
  expect((await signIn(OLD)).status).toBe(401)
  expect((await signIn(NEW)).status).toBe(200)
})

describe('nothing changes, and it says why,', () => {
  /** Expects the dialog to say `message`, with the focus on `label`, and no session to end. */
  async function isRefused(message: string, label = /^Current password/) {
    expect((await findByRole(dialog(), 'alert')).textContent).toBe(message)
    await flushPromises()
    expect(document.activeElement).toBe(field(label))
    expect(field(/^New password \(/).value).not.toBe('')
    expect(await isSignedIn(there)).toBe(true)
    expect((await signIn(OLD)).status).toBe(200)
  }

  test('if the present password is wrong, and one can try again', async () => {
    submit('something-else', NEW)
    await isRefused('That is not your current password.')
    expect(field(/^Current password/).getAttribute('aria-invalid')).toBe('true')
    submit(OLD, NEW)
    await findByRole(document.body, 'dialog', { name: 'Your password is changed' })
  })

  test('if the two new ones are not the same', async () => {
    submit(OLD, NEW, `${NEW}s`)
    await isRefused('The two new passwords are not the same.', /^New password again/)
  })

  test.each([
    ['short', 'seven77', 'The new password needs at least 8 characters.'],
    ['long', 'x'.repeat(129), 'The new password can have at most 128 characters.'],
  ])('if the new one is too %s', async (_, chosen, message) => {
    submit(OLD, chosen)
    await isRefused(message, /^New password \(/)
  })

  test('if the server does not answer', async () => {
    instead['change-password'] = () => Promise.reject(new TypeError('Failed to fetch'))
    submit(OLD, NEW)
    await isRefused('Scamper cannot reach the server. Check your connection and try again.')
  })

  test('if the proxy says that there is no server', async () => {
    instead['change-password'] = () => Promise.resolve(new Response('', { status: 502 }))
    submit(OLD, NEW)
    await isRefused('Scamper could not change your password. Try again in a moment.')
  })

  test('if there were too many tries', async () => {
    instead['change-password'] = () =>
      Promise.resolve(Response.json({ message: 'Too many requests.' }, { status: 429 }))
    submit(OLD, NEW)
    await isRefused('That was too many tries at once. Wait ten seconds and try again.')
  })

  test('if the session has ended', async () => {
    here = ''
    submit(OLD, NEW)
    await isRefused('Your session ended. Close this and sign in again.')
  })
})

test('it says so if the other sessions could not be ended', async () => {
  instead['revoke-other-sessions'] = () => Promise.reject(new TypeError('Failed to fetch'))
  submit(OLD, NEW)
  const done = await findByRole(document.body, 'dialog', { name: 'Your password is changed' })
  expect(done.textContent).toContain('could not sign you out on other computers')
  expect((await signIn(NEW)).status).toBe(200)
})

test('closing it meanwhile does not hide that the password is changed', async () => {
  let goOn: () => void = () => undefined
  const waiting = new Promise<void>((resolve) => { goOn = resolve })
  const change = JSON.stringify({ currentPassword: OLD, newPassword: NEW })
  instead['change-password'] = () =>
    waiting.then(() => ask('change-password', here, { method: 'POST', body: change }))
  submit(OLD, NEW)
  getByRole(dialog(), 'button', { name: 'Cancel' }).click()
  await flushPromises()
  expect(document.body.textContent).not.toContain('Change your password')
  goOn()
  await findByRole(document.body, 'dialog', { name: 'Your password is changed' })
})

test('a password manager can tell whose password it is, and which is new', () => {
  const inputs = [...dialog().querySelectorAll('input')]
  expect(inputs.map(({ autocomplete }) => autocomplete))
    .toEqual(['username', 'current-password', 'new-password', 'new-password'])
  expect([inputs[0].value, inputs[0].hidden]).toEqual([EMAIL, true])
})
