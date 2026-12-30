// What a page does when a part of its code does not arrive. See public/js/missing-code.js.

import type { Page } from 'playwright'
import { expect, test } from 'vitest'

import { signIn, start } from './scamper'
import { SCAMPER_URL, student } from './server'

const message = (page: Page) =>
  page.getByRole('alert').filter({ hasText: 'A part of Scamper could not be loaded' })

/** Every page needs this one before it can start. WebKit does not ask for it again by itself. */
const VUE = '**/assets/runtime-dom*.js'

test.for([
  ['', VUE],
  ['', '**/assets/scamper-ide-*.js'],
  // The standard library, which the IDE asks for only once it has started.
  ['', '**/assets/programs-*.js'],
  ['projects.html', VUE],
  ['labs.html', VUE],
  ['admin', VUE],
  ['docs.html', VUE],
  ['files.html', VUE],
])('"/%s" says so if it lacks %s, and comes up once it is there', async ([address, lost]) => {
  const page = await signIn(student(1))
  await page.route(lost, (route) => route.abort('connectionfailed'))
  await page.goto(`${SCAMPER_URL}/${address}`)
  await message(page).waitFor()

  await page.unroute(lost)
  await page.getByRole('button', { name: 'Reload' }).click()
  await page.locator('#app[data-v-app]').waitFor()
  expect(await message(page).count()).toBe(0)
})

test('the IDE stays if it lacks something later', async () => {
  const page = await signIn(student(1))
  let asked = 0
  await page.route('**/assets/live-document*.js', async (route) => {
    asked++
    await route.abort('connectionfailed')
  })
  await start(page)
  await expect.poll(() => asked).toBeGreaterThan(0)
  await page.waitForTimeout(500)
  expect(await message(page).count()).toBe(0)
  expect(await page.getByRole('button', { name: 'Sign out' }).isVisible()).toBe(true)
})
