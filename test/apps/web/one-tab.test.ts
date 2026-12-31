import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

// Two tabs that share the locks and the channel of the browser. Each has its own copy of
// the modules, as each has a page of its own.

const LOCK_NAME = 'scamper-single-instance'
const USE_HERE = 'scamper-use-here'

async function openTab(handOver: () => Promise<string | null> = () => Promise.resolve(null)) {
  vi.resetModules()
  const { useOneTab } = await import('../../../src/app/web/composables/use-one-tab')
  const hooks = { handOver: vi.fn(handOver), letGo: vi.fn(), reload: vi.fn() }
  const tab = useOneTab(hooks)
  const onStart = vi.fn()
  void tab.claim().then(onStart)
  tabs.push(tab)
  return { ...hooks, tab, onStart }
}

let tabs: { release: () => void }[]
let locks: FakeLocks

beforeEach(() => {
  tabs = []
  installMemoryStorage()
  sessionStorage.clear()
  locks = FakeLocks.install()
})

afterEach(() => {
  for (const tab of tabs) tab.release()
  FakeLocks.uninstall()
  uninstallMemoryStorage()
  vi.useRealTimers()
})

test('the first tab starts, and the second waits until that is closed', async () => {
  const first = await openTab()
  await vi.waitFor(() => { expect(first.onStart).toHaveBeenCalled() })
  const second = await openTab()
  await vi.waitFor(() => { expect(second.tab.elsewhere.value).toBe('other') })
  expect(second.onStart).not.toHaveBeenCalled()

  first.tab.release()
  await vi.waitFor(() => { expect(second.onStart).toHaveBeenCalled() })
  expect(second.tab.elsewhere.value).toBeNull()
  expect(first.handOver).not.toHaveBeenCalled()
})

test('"Use Scamper here" has the other tab save first', async () => {
  let hasSaved = false
  const first = await openTab(async () => {
    await new Promise((resolve) => setTimeout(resolve, 50))
    hasSaved = true
    return null
  })
  const second = await openTab()
  await vi.waitFor(() => { expect(second.tab.elsewhere.value).toBe('other') })
  second.onStart.mockImplementation(() => { expect(hasSaved).toBe(true) })
  await second.tab.useHere()
  await vi.waitFor(() => { expect(second.onStart).toHaveReturned() })
  expect(second.tab.elsewhere.value).toBeNull()
  await vi.waitFor(() => { expect(first.tab.elsewhere.value).toBe('saved') })
  // It has closed everything itself, with everything saved.
  expect(first.letGo).not.toHaveBeenCalled()

  // And back again, for which the first one loads anew. Until then, the second has the files.
  await first.tab.useHere()
  expect(first.reload).toHaveBeenCalledOnce()
  expect(second.handOver).not.toHaveBeenCalled()
  const again = await openTab()
  await vi.waitFor(() => { expect(again.onStart).toHaveBeenCalled() })
  expect(second.handOver).toHaveBeenCalledOnce()
  expect(second.tab.elsewhere.value).toBe('saved')
  expect(sessionStorage.getItem(USE_HERE)).toBeNull()
})

test('a tab that cannot save keeps the files', async () => {
  let problem: string | null = 'lab.scm'
  const first = await openTab(() => Promise.resolve(problem))
  const second = await openTab()
  await vi.waitFor(() => { expect(second.tab.elsewhere.value).toBe('other') })
  await second.tab.useHere()
  expect(second.tab.unsaved.value).toBe('lab.scm')
  expect(second.tab.elsewhere.value).toBe('other')
  expect(second.tab.isAsking.value).toBe(false)
  expect(second.onStart).not.toHaveBeenCalled()
  expect(first.tab.elsewhere.value).toBeNull()

  // It can be asked again, and still goes on by itself once the first is closed.
  problem = null
  first.tab.release()
  await vi.waitFor(() => { expect(second.onStart).toHaveBeenCalled() })
})

test.each([
  ['does not answer', 3000, false],
  ['answers and then hangs', 10_000, true],
])('a tab that %s loses the files', async (_, wait, isAnswering) => {
  const first = await openTab(() => new Promise(() => undefined))
  // As in a tab that the browser has frozen.
  if (!isAnswering) vi.spyOn(BroadcastChannel.prototype, 'postMessage').mockReturnValue()
  const second = await openTab()
  await vi.waitFor(() => { expect(second.tab.elsewhere.value).toBe('other') })
  vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
  void second.tab.useHere()
  if (isAnswering) await vi.waitFor(() => { expect(first.handOver).toHaveBeenCalled() })
  await new Promise((resolve) => setImmediate(resolve))
  await vi.advanceTimersByTimeAsync(wait - 100)
  expect(second.onStart).not.toHaveBeenCalled()
  await vi.advanceTimersByTimeAsync(200)
  vi.useRealTimers()
  await vi.waitFor(() => { expect(second.onStart).toHaveBeenCalled() })
  // Without saving, or its old text would go over what the second one has by now.
  expect(first.letGo).toHaveBeenCalledOnce()
  expect(first.tab.elsewhere.value).toBe('taken')
  vi.restoreAllMocks()
})

test('of three tabs, the one gets the files whose button was pressed', async () => {
  const first = await openTab()
  await vi.waitFor(() => { expect(first.onStart).toHaveBeenCalled() })
  const second = await openTab()
  await vi.waitFor(() => { expect(second.tab.elsewhere.value).toBe('other') })
  const third = await openTab()
  await vi.waitFor(() => { expect(third.tab.elsewhere.value).toBe('other') })
  await third.tab.useHere()
  await vi.waitFor(() => { expect(third.onStart).toHaveBeenCalled() })
  expect(second.onStart).not.toHaveBeenCalled()

  // Closing that one leads to the one that has waited longest.
  third.tab.release()
  await vi.waitFor(() => { expect(second.onStart).toHaveBeenCalled() })
  expect(first.reload).not.toHaveBeenCalled()
})

test('a tab that lost the files loads anew once they are free', async () => {
  const first = await openTab()
  const second = await openTab()
  await vi.waitFor(() => { expect(second.tab.elsewhere.value).toBe('other') })
  await second.tab.useHere()
  await vi.waitFor(() => { expect(first.tab.elsewhere.value).toBe('saved') })
  second.tab.release()
  await vi.waitFor(() => { expect(first.reload).toHaveBeenCalledOnce() })
  expect(sessionStorage.getItem(USE_HERE)).toBeNull()
  expect(locks.isHeld(LOCK_NAME)).toBe(true)
})
