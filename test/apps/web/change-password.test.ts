import {
  configure,
  findByRole,
  fireEvent,
  getByLabelText,
  getByRole,
  queryByRole,
  waitFor,
} from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { createAccount } from '../../../server/src/accounts'
import { createClient } from '../../../src/app/web/auth-client'
import ChangePasswordModal from '../../../src/app/web/components/ChangePasswordModal.vue'
import ModalHost from '../../../src/app/web/components/ModalHost.vue'
import { activeModal, dismissModal } from '../../../src/app/web/composables/use-modals'
import { required } from '../../dom'
import { memoryAuth, ORIGIN } from '../../server/memory-auth'

// Changing one's own password (#920), with the server's own sign-in at the other end.

// Instead of one second, since hashing passwords can take longer on a busy computer.
configure({ asyncUtilTimeout: 5000 })

const EMAIL = 'ada@example.edu'
const OLD = 'the-old-password'
const NEW = 'the-new-password'

let auth: ReturnType<typeof memoryAuth>['auth']
/** The cookies of the browser that the page is in, and of another one. */
let here: string
let there: string
/**
 * What answers a request of the page instead of the server, by a part of its address. It
 * gets a function that asks the server after all.
 */
let instead: Partial<Record<
  string,
  (request: () => Promise<Response>, signal?: AbortSignal | null) => Promise<Response>
>>
/** Whether the dialog has said that the session has ended. */
let isSignedOut: boolean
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

/** What the page has asked the server for. */
let asked: string[]

beforeEach(async () => {
  ({ auth } = memoryAuth())
  await createAccount(auth, EMAIL, 'Ada', OLD)
  here = await newSession()
  there = await newSession()
  instead = {}
  isSignedOut = false
  asked = []
  vi.stubGlobal('fetch', async (input: string | URL, init?: RequestInit) => {
    const path = String(input).split('/api/auth/')[1]
    asked.push(path)
    const request = () => ask(path, here, init)
    const response = await (instead[path]?.(request, init?.signal) ?? request())
    // As the browser takes them.
    for (const each of response.headers.getSetCookie()) here = each.split(';')[0]
    return response
  })
  const page = mount({
    components: { ChangePasswordModal, ModalHost },
    data: () => ({ isOpen: true, client: createClient(`${ORIGIN}/api/v1`), email: EMAIL }),
    methods: { signedOut: () => { isSignedOut = true } },
    template: `
      <ChangePasswordModal
        v-if="isOpen"
        :client="client"
        :email="email"
        @close="isOpen = false"
        @signed-out="signedOut"
      />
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

  test('if the new one is too short', async () => {
    submit(OLD, 'seven77')
    await isRefused('The new password needs at least 8 characters.', /^New password \(/)
    // Which the server would count as a wrong one.
    expect(asked).not.toContain('change-password')
  })

  // The server does not say which.
  test.each([
    ['new', OLD, 'x'.repeat(129)],
    ['present', 'x'.repeat(129), NEW],
  ])('if the %s one is too long', async (_, current, chosen) => {
    submit(current, chosen)
    await isRefused('A password can have at most 128 characters.')
    expect(dialog().querySelector('[aria-invalid=true]')).toBeNull()
  })

  test('if there were too many tries', async () => {
    instead['change-password'] = () =>
      Promise.resolve(Response.json({ message: 'Too many requests.' }, { status: 429 }))
    submit(OLD, NEW)
    await isRefused('That was too many tries. Wait a minute and try again.')
  })
})

describe('without an answer, it says that the password may have changed,', () => {
  const MAYBE =
    'The server did not answer. Your password may have changed already: try again to ' +
    'find out, or sign in with the new one next time.'

  const message = async () => (await findByRole(dialog(), 'alert')).textContent

  /** The server does as asked, and its answer gets lost. */
  const loseAnswer = async (request: () => Promise<Response>) => {
    await request()
    throw new TypeError('Failed to fetch')
  }

  test('and what it means if the present one is wrong at the next try', async () => {
    instead['change-password'] = loseAnswer
    submit(OLD, NEW)
    expect(await message()).toBe(MAYBE)
    expect(await isSignedIn(there)).toBe(false)
    instead = {}
    submit(OLD, NEW)
    await waitFor(async () => {
      expect(await message()).toBe(
        'That is not your current password. If it was before, it has changed, and the new ' +
        'one counts now.',
      )
    })
    expect((await signIn(NEW)).status).toBe(200)
  })

  test('and the next try changes it if it has not', async () => {
    instead['change-password'] = () => Promise.resolve(new Response('', { status: 502 }))
    submit(OLD, NEW)
    expect(await message()).toBe(MAYBE)
    instead = {}
    submit(OLD, NEW)
    await findByRole(document.body, 'dialog', { name: 'Your password is changed' })
  })

  test('and it does not wait for one forever', async () => {
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    try {
      instead['change-password'] = (_, signal) => new Promise((_resolve, reject) => {
        signal?.addEventListener('abort', () => { reject(new Error('Aborted')) })
      })
      submit(OLD, NEW)
      await vi.advanceTimersByTimeAsync(14_000)
      expect(queryByRole(dialog(), 'alert')).toBeNull()
      await vi.advanceTimersByTimeAsync(1_000)
      expect(getByRole(dialog(), 'alert').textContent).toBe(MAYBE)
    } finally {
      vi.useRealTimers()
    }
  })
})

describe('while the server is at it,', () => {
  let requests: number
  let goOn: () => void

  beforeEach(() => {
    requests = 0
    const waiting = new Promise<void>((resolve) => { goOn = resolve })
    instead['change-password'] = async (request) => {
      requests++
      await waiting
      return request()
    }
  })

  test('submitting again asks only once', async () => {
    submit(OLD, NEW)
    const form = required(dialog().querySelector('form'), 'the form')
    fireEvent.submit(form)
    await flushPromises()
    fireEvent.submit(form)
    await flushPromises()
    expect(requests).toBe(1)
    goOn()
    await findByRole(document.body, 'dialog', { name: 'Your password is changed' })
    expect(requests).toBe(1)
  })

  test('one cannot close the dialog', async () => {
    submit(OLD, NEW)
    await flushPromises()
    const cancel = getByRole<HTMLButtonElement>(dialog(), 'button', { name: 'Cancel' })
    const escape = () => fireEvent(dialog(), new Event('cancel', { cancelable: true }))
    // `fireEvent` says whether nothing prevented it.
    expect([cancel.disabled, escape()]).toEqual([true, false])
    goOn()
    await findByRole(document.body, 'dialog', { name: 'Your password is changed' })
  })
})

// A screen reader reads out an alert that comes, and not one that stays as it is.
test('a second try takes the message away before it says the same', async () => {
  submit(OLD, NEW, 'another')
  const first = await findByRole(dialog(), 'alert')
  submit(OLD, NEW, 'another')
  await flushPromises()
  const second = await findByRole(dialog(), 'alert')
  expect(second.textContent).toBe(first.textContent)
  expect([first.isConnected, second.isConnected]).toEqual([false, true])
})

test('if the session has ended, it has one sign in again', async () => {
  here = ''
  submit(OLD, NEW)
  await waitFor(() => { expect(isSignedOut).toBe(true) })
  expect(activeModal.value).toBeNull()
  expect((await signIn(OLD)).status).toBe(200)
})

test('a password manager can tell whose password it is, and which is new', () => {
  const inputs = [...dialog().querySelectorAll('input')]
  expect(inputs.map(({ autocomplete }) => autocomplete))
    .toEqual(['username', 'current-password', 'new-password', 'new-password'])
  expect([inputs[0].value, inputs[0].hidden]).toEqual([EMAIL, true])
})
