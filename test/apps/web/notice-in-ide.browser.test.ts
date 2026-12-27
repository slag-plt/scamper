import { findByRole, getByRole, queryByRole, waitFor } from '@testing-library/dom'
import { page, userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { createApp } from 'vue'

import '../../../src/app/web/index.css'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import '../../../src/app/web/renderers'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import { query } from '../../dom'
import { MockFileSystem } from '../../stubs/mock-file-system'

// The notice for everyone (#920) comes while someone types, and must not be in their way.
// Only a browser lays out the page and has a focus that can be lost.

await initialize()

const TEXT = 'Scamper is down on Friday from 5 to 6 pm. Save your work before that, and sign out.'

let app: ReturnType<typeof createApp>

beforeEach(async () => {
  localStorage.clear()
  const fs = new MockFileSystem()
  await fs.saveFile('lab.scm', '')
  // More than there is room for.
  for (let i = 0; i < 40; i++) await fs.saveFile(`notes${i.toString()}.scm`, '')
  FS.setBackend(FS.localBackend(fs))
  document.body.innerHTML = '<div id="app"></div>'
  app = createApp(IdeApp)
  app.mount('#app')
})

afterEach(async () => {
  app.unmount()
  Connectivity.stop()
  document.body.innerHTML = ''
  await page.viewport(1280, 800)
})

const box = (selector: string) => query(document.body, selector).getBoundingClientRect()

test.each([[1280, 800], [480, 640]])('is above the IDE at %i by %i', async (width, height) => {
  await page.viewport(width, height)
  ;(await findByRole(document.body, 'button', { name: 'Open lab.scm' })).click()
  await waitFor(() => getByRole(document.body, 'button', { name: 'Actions for lab.scm' }))
  const editor = query(document.body, '.cm-content')
  editor.focus()
  await userEvent.keyboard('one ')
  expect(box('.ide-app').top).toBe(0)

  Connectivity.notice.value = { text: TEXT, at: '2026-12-27T14:00:00.000Z', endsAt: null }
  await waitFor(() => { expect(document.body.textContent).toContain(TEXT) })
  await userEvent.keyboard('two')
  expect(editor.textContent).toBe('one two')
  expect(document.activeElement).toBe(editor)

  const bar = box('.bar')
  expect([bar.top, bar.left, bar.width]).toEqual([0, 0, width])
  expect(box('.ide-app').top).toBeCloseTo(bar.bottom, 0)
  expect(box('.ide-app').bottom).toBeCloseTo(height, 0)
  const { scrollWidth, scrollHeight } = document.documentElement
  expect([scrollWidth, scrollHeight]).toEqual([width, height])

  getByRole(document.body, 'button', { name: 'Hide this notice' }).click()
  await waitFor(() => { expect(document.body.textContent).not.toContain(TEXT) })
  expect(queryByRole(document.body, 'button', { name: 'Hide this notice' })).toBeNull()
  expect([box('.ide-app').top, box('.ide-app').height]).toEqual([0, height])
})
