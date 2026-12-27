import { afterEach, beforeEach, expect, test, vi } from 'vitest'

// What the IDE's page does before there is an IDE (#903): `ide.ts` runs as it is loaded.

const page = vi.hoisted(() => ({
  mount: vi.fn(),
  leaveFor: vi.fn(),
  initializeBackend: vi.fn<() => Promise<boolean>>(),
  hasPassword: true,
}))
vi.mock('vue', async (original) => ({
  ...await original<object>(),
  createApp: () => ({ mount: page.mount }),
}))
vi.mock('../../../src/app/web/components/IdeApp.vue', () => ({ default: {} }))
vi.mock('../../../src/scamper', () => ({ initialize: () => Promise.resolve() }))
vi.mock('../../../src/app/web/page-project', async (original) => ({
  ...await original<object>(),
  leaveFor: page.leaveFor,
}))
vi.mock('../../../src/app/web/server-session', () => ({
  initializeBackend: page.initializeBackend,
  serverSession: () => ({ methods: { password: page.hasPassword } }),
}))

beforeEach(() => {
  vi.resetModules()
  page.mount.mockClear()
  page.leaveFor.mockClear()
  page.hasPassword = true
  document.body.innerHTML = '<div id="app"></div>'
  window.history.replaceState(null, '', '/?project=lab')
})
afterEach(() => { window.history.replaceState(null, '', '/') })

const load = () => import('../../../src/app/web/ide')

test('it shows the project that is there', async () => {
  page.initializeBackend.mockResolvedValue(true)
  await load()
  expect(page.mount.mock.calls).toEqual([['#app']])
  expect(page.leaveFor).not.toHaveBeenCalled()
})

test('it goes to the list if the project is missing, and is not in the way back', async () => {
  page.initializeBackend.mockResolvedValue(false)
  await load()
  expect(page.leaveFor.mock.calls).toEqual([['projects.html?missing=lab', 'replace']])
  expect(page.mount).not.toHaveBeenCalled()
})

// Without any storage it says something else, see `window-without-file-storage.test.ts`.
test.each([true, false])('it says why storage fails, and offers to sign in: %s', async (can) => {
  page.hasPassword = can
  page.initializeBackend.mockRejectedValue(new Error('disk broke'))
  await expect(load()).rejects.toThrow('disk broke')
  expect(document.body.textContent).toContain('Scamper cannot open the files in this browser. (disk broke)')
  expect(document.querySelector('a')?.getAttribute('href') ?? null)
    .toBe(can ? 'projects.html?missing=lab' : null)
  expect(page.mount).not.toHaveBeenCalled()
})
