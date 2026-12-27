import { enableAutoUnmount, flushPromises, mount } from '@vue/test-utils'
import { findByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { userEvent } from 'vitest/browser'
import { h, nextTick, ref } from 'vue'
import AppModal from '../../src/app/web/components/AppModal.vue'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { MockFileSystem } from '../stubs/mock-file-system'
import { initialize } from '../../src/scamper'
import { query } from '../dom'

vi.mock('../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

await initialize()

// #817: every second dismissal of a dialog went unreported, so its owner still
// thought it was open and could not open it again. jsdom has neither showModal()
// nor close(), and a native dialog ignores a synthetic Esc, so this needs a
// browser and real input.

const pressEsc = () => userEvent.keyboard('{Escape}')

// Forced, since the open dialog is what receives a click on its backdrop.
const clickBackdrop = () =>
  userEvent.click(document.body, { position: { x: 5, y: 5 }, force: true })

const openDialogs = () => document.querySelectorAll('dialog[open]').length

enableAutoUnmount(afterEach)

describe('a dialog can be dismissed any number of times (#817)', () => {
  const open = ref(false)
  const dismissable = ref(true)
  const onDismiss = vi.fn(() => {
    open.value = false
  })

  /** Opens or closes the dialog as its owner does, by changing `open`. */
  async function setOpen(value: boolean) {
    open.value = value
    await nextTick()
  }

  beforeEach(() => {
    open.value = false
    dismissable.value = true
    onDismiss.mockClear()
    const props = () => ({ open: open.value, dismissable: dismissable.value, onDismiss })
    mount(() => h(AppModal, props(), () => 'Hello'), { attachTo: document.body })
  })

  test.each([
    ['Esc', pressEsc],
    ['a backdrop click', clickBackdrop],
  ])('%s is reported every time', async (_, dismiss) => {
    for (let round = 1; round <= 4; round++) {
      await setOpen(true)
      expect(openDialogs(), `round ${String(round)}`).toBe(1)
      await dismiss()
      await expect.poll(openDialogs).toBe(0)
      await expect
        .poll(() => onDismiss.mock.calls.length, { message: 'dismissals' })
        .toBe(round)
    }
  })

  test('a close by the owner is not reported as a dismissal', async () => {
    const closed = vi.fn()
    query(document.body, 'dialog').addEventListener('close', closed)
    for (let round = 1; round <= 3; round++) {
      await setOpen(true)
      await setOpen(false)
      await expect.poll(() => closed.mock.calls.length).toBe(round)
    }
    expect(onDismiss).not.toHaveBeenCalled()
  })

  test('one that cannot be dismissed stays open, however often one presses Esc (#920)', async () => {
    const closed = vi.fn()
    query(document.body, 'dialog').addEventListener('close', closed)
    dismissable.value = false
    await setOpen(true)
    // Until the browser shuts it without asking.
    await expect
      .poll(async () => {
        await pressEsc()
        return closed.mock.calls.length
      })
      .toBeGreaterThan(0)
    expect(openDialogs()).toBe(1)
    expect(onDismiss).not.toHaveBeenCalled()
  })

  test('a dialog reopened before its close event arrives stays open', async () => {
    const closed = vi.fn()
    query(document.body, 'dialog').addEventListener('close', closed)
    await setOpen(true)
    await setOpen(false)
    await setOpen(true)
    expect(closed).not.toHaveBeenCalled()
    await expect.poll(() => closed.mock.calls.length).toBe(1)
    await nextTick()
    expect(onDismiss).not.toHaveBeenCalled()
    expect(openDialogs()).toBe(1)
  })
})

describe('Preferences reopens after Esc (#817)', () => {
  beforeEach(async () => {
    FS.setBackend(FS.localBackend(new MockFileSystem()))
    localStorage.clear()
    mount(IdeApp, { attachTo: document.body })
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
  })

  test('Ctrl+, opens it every time', async () => {
    for (let round = 1; round <= 4; round++) {
      await userEvent.keyboard('{Control>},{/Control}')
      await expect
        .poll(openDialogs, { message: `open in round ${String(round)}` })
        .toBe(1)
      await pressEsc()
      await expect.poll(openDialogs).toBe(0)
      // The browser reports the dismissal with the next frame, not at once.
      await new Promise(requestAnimationFrame)
    }
  })
})
