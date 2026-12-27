import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import type { Account } from '../../../src/app/shared/use-account'
import { messageOf, useFresh } from '../../../src/app/shared/use-fresh'
import { NotSignedInError } from '../../../src/fs/session'
import { ServerUnreachableError } from '../../../src/fs/unreachable'

// How a page beside the IDE keeps up to date, without a page.

const account = { isDialogOpen: false, askToSignInAgain: vi.fn() }
const show = vi.fn<() => Promise<void>>()
let fresh: ReturnType<typeof useFresh>
let unmount: () => void

/** Opens a page that asks for something, with `show`. */
async function open() {
  const page = mount({
    setup() {
      fresh = useFresh(account as unknown as Account, show, (e) => `Broken: ${messageOf(e)}`)
      return () => null
    },
  })
  unmount = () => { page.unmount() }
  await vi.advanceTimersByTimeAsync(0)
}

const comeBack = () => window.dispatchEvent(new Event('focus'))
const says = () => [fresh.isAway.value, fresh.error.value]

beforeEach(() => {
  vi.useFakeTimers()
  show.mockReset().mockResolvedValue()
  account.isDialogOpen = false
  account.askToSignInAgain.mockClear()
})

afterEach(() => {
  unmount()
  vi.useRealTimers()
})

test('it asks as the page opens, and when one comes back to it', async () => {
  await open()
  expect(show).toHaveBeenCalledOnce()
  expect(says()).toEqual([false, null])
  comeBack()
  await vi.advanceTimersByTimeAsync(0)
  expect(show).toHaveBeenCalledTimes(2)
})

test('it does not while someone signs in', async () => {
  await open()
  account.isDialogOpen = true
  comeBack()
  await vi.advanceTimersByTimeAsync(0)
  expect(show).toHaveBeenCalledOnce()
})

test('it goes on asking a server that does not answer, but only for as long as it is there', async () => {
  show.mockRejectedValue(new ServerUnreachableError())
  await open()
  expect(says()).toEqual([true, null])
  await vi.advanceTimersByTimeAsync(3000)
  expect(show).toHaveBeenCalledTimes(2)
  unmount()
  await vi.advanceTimersByTimeAsync(10_000)
  expect(show).toHaveBeenCalledTimes(2)
})

test('it says what went wrong last, and nothing once it works', async () => {
  show.mockRejectedValueOnce(new ServerUnreachableError()).mockRejectedValueOnce(new Error('no'))
  await open()
  await vi.advanceTimersByTimeAsync(3000)
  expect(says()).toEqual([false, 'Broken: no'])
  comeBack()
  await vi.advanceTimersByTimeAsync(0)
  expect(says()).toEqual([false, null])
})

test('it has whose session has ended sign in again', async () => {
  show.mockRejectedValue(new NotSignedInError())
  await open()
  expect(account.askToSignInAgain).toHaveBeenCalledOnce()
  expect(says()).toEqual([false, null])
})

test.each(['works', 'fails'])('something older that %s after all changes nothing', async (how) => {
  let settle: () => void = () => undefined
  show.mockReturnValue(new Promise((resolve, reject) => {
    settle = how === 'works' ? resolve : () => { reject(new ServerUnreachableError()) }
  }))
  await open()
  await fresh.attempt(() => Promise.reject(new Error('newer')))
  settle()
  await vi.advanceTimersByTimeAsync(3000)
  expect(says()).toEqual([false, 'Broken: newer'])
  expect(show).toHaveBeenCalledOnce()
})
