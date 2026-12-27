import { getByRole, queryByRole } from '@testing-library/dom'
import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { defineComponent, nextTick, type Component } from 'vue'

import AdminApp from '../../../src/app/admin/AdminApp.vue'
import DocsApp from '../../../src/app/docs/DocsApp.vue'
import LabsApp from '../../../src/app/labs/LabsApp.vue'
import ProjectsApp from '../../../src/app/projects/ProjectsApp.vue'
import NoticeBar from '../../../src/app/shared/NoticeBar.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { setAccount } from '../../../src/fs/account'
import { required } from '../../dom'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { Site } from '../../stubs/site'
import { says } from '../page'

// The notice for everyone (#920) on top of a page. The browser tests have it in the IDE.

let unmounts: (() => void)[] = []

beforeEach(() => { installMemoryStorage() })

afterEach(() => {
  for (const unmount of unmounts) unmount()
  unmounts = []
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/')
  vi.useRealTimers()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

/** @returns the page, or the part of one */
function open(component: Component): HTMLElement {
  const page = mount(component, { attachTo: document.body })
  unmounts.push(() => { page.unmount() })
  return required((page.element as HTMLElement).parentElement, 'the page around it')
}

/** Has the server say `text`, set then, as each answer to the heartbeat does anew. */
async function hear(text: string | null, at = '2026-12-27T14:00:00.000Z') {
  Connectivity.notice.value = text === null ? null : { text, at, endsAt: null }
  await nextTick()
}

describe('the bar', () => {
  beforeEach(() => { vi.useFakeTimers() })

  /** Opens a page that has only that, and waits until a screen reader knows it. */
  function openBar() {
    const page = open(defineComponent({
      components: { NoticeBar }, template: '<section><NoticeBar /></section>',
    }))
    vi.advanceTimersByTime(1000)
    return page
  }

  /** @returns what a screen reader is given to read out */
  const readOut = (page: HTMLElement) => page.querySelector('[aria-live="polite"]')?.textContent

  /** @returns what one sees, which a screen reader does not have once more */
  const seen = (page: HTMLElement) =>
    page.querySelector('p[aria-hidden="true"]')?.textContent ?? ''

  const hideButton = (page: HTMLElement) =>
    queryByRole(page, 'button', { name: 'Hide this notice' })

  async function hide(page: HTMLElement) {
    getByRole(page, 'button', { name: 'Hide this notice' }).click()
    await nextTick()
  }

  test('shows what the server says, as text only', async () => {
    const page = openBar()
    expect([page.textContent, hideButton(page)]).toEqual(['', null])
    const text = 'Down <b>today</b>: https://example.edu'
    await hear(text)
    expect([seen(page), readOut(page)]).toEqual([text, text])
    expect(page.querySelector('b, a')).toBeNull()
    await hear(null)
    expect([page.textContent, hideButton(page)]).toEqual(['', null])
  })

  test('is there at once, and read out once a screen reader knows the page', async () => {
    await hear('Down today')
    const page = open(NoticeBar)
    expect([seen(page), readOut(page)]).toEqual(['Down today', ''])
    expect(hideButton(page)).not.toBeNull()
    const changed = vi.fn()
    new MutationObserver(changed)
      .observe(page, { childList: true, characterData: true, subtree: true })
    vi.advanceTimersByTime(1000)
    await nextTick()
    expect(readOut(page)).toBe('Down today')
    expect(changed).toHaveBeenCalledOnce()
    await hear('Down today')
    await nextTick()
    expect(changed).toHaveBeenCalledOnce()
    expect(document.activeElement).toBe(document.body)
  })

  test('stays hidden in this browser until there is another, also with the same text', async () => {
    const page = openBar()
    await hear('Down today')
    await hide(page)
    expect([page.textContent, hideButton(page)]).toEqual(['', null])
    await hear('Down today')
    const next = openBar()
    await nextTick()
    expect([page.textContent, next.textContent]).toEqual(['', ''])
    await hear('Down today', '2027-01-03T14:00:00.000Z')
    expect([seen(page), seen(next)]).toEqual(['Down today', 'Down today'])
  })

  test('hides in the other tabs, too', async () => {
    const page = openBar()
    await hear('Down today')
    const newValue = Connectivity.notice.value?.at
    window.dispatchEvent(new StorageEvent('storage', { key: 'scamper-theme', newValue }))
    await nextTick()
    expect(seen(page)).toBe('Down today')
    window.dispatchEvent(new StorageEvent('storage', { key: 'scamper.notice.hidden', newValue }))
    await nextTick()
    expect(page.textContent).toBe('')
  })

  test('hides on this page in a browser that keeps nothing', async () => {
    Object.defineProperty(window, 'localStorage', {
      get: () => { throw new Error('Not allowed') }, configurable: true,
    })
    const page = openBar()
    await hear('Down today')
    await hide(page)
    expect(page.textContent).toBe('')
  })
})

describe.each<[string, Component]>([
  ['Projects', ProjectsApp],
  ['Labs', LabsApp],
  ['the administrators\'', AdminApp],
  ['the documentation', DocsApp],
])('the page: %s', (_, page) => {
  /** The addresses that it asks for. */
  let asked: string[]

  function visit(site: Site) {
    asked = []
    const { fetch } = globalThis
    vi.stubGlobal('fetch', (input: string | URL | Request, init?: RequestInit) => {
      asked.push(input instanceof Request ? input.url : String(input))
      return fetch(input, init)
    })
    site.user = null
    open(page)
  }

  test('shows the notice to someone who is not signed in', async () => {
    const site = Site.install()
    await site.stores.notices.set('Down on Friday', null)
    visit(site)
    await says('Down on Friday')
  })

  test('asks no server where there is none', async () => {
    const site = Site.install()
    site.hasServer = false
    visit(site)
    await vi.waitFor(() => { expect(asked).toContain('/config.json') })
    await new Promise((resolve) => setTimeout(resolve, 100))
    expect(asked.filter((url) => url !== '/config.json')).toEqual([])
  })
})
