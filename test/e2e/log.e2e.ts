// Two people have a project together, and an administrator sees in the log what they did
// (#920). See `scamper.ts` for what it needs.

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  nameOf,
  openBrowser,
  PROJECTS_URL,
  SCAMPER_URL,
  setting,
  signIn,
} from './scamper'

describe.each(BROWSERS)('the log with %s', (browserName) => {
  let browser: Browser
  let admin: Page
  let owner: Page
  let partner: Page
  let names: { owner: string; partner: string }
  let id: string
  // Which nobody else has, also in another run.
  const project = `Essay <b>${browserName}</b> ${Date.now().toString()}`

  beforeAll(async () => {
    browser = await openBrowser(browserName)
    admin = await signIn(browser, setting('SCAMPER_ADMINISTRATOR'))
    owner = await signIn(browser)
    partner = await signIn(browser, setting('SCAMPER_PARTNER'))
    names = { owner: await nameOf(owner), partner: await nameOf(partner) }

    const made = await owner.request.post(PROJECTS_URL, { data: { name: project } })
    id = ((await made.json()) as { id: string }).id
    const shared = await owner.request.put(`${PROJECTS_URL}/${id}/sharing/links/view`)
    const { links } = (await shared.json()) as { links: { view: string } }
    const joined = await partner.request.post(`${PROJECTS_URL}/join`, { data: { link: links.view } })
    expect(joined.status()).toBe(200)
  })

  afterAll(async () => {
    await owner.request.delete(`${PROJECTS_URL}/${id}/sharing`)
    await owner.request.delete(`${PROJECTS_URL}/${id}`)
    await browser.close()
  })

  /** @returns what the log says of the project, the newest first, without the time */
  const entries = async () =>
    (await admin.getByRole('listitem').filter({ hasText: project }).locator('p').allInnerTexts())

  test('has who shared what with whom, for everyone or one of them', async () => {
    await admin.goto(`${SCAMPER_URL}/admin`)
    await admin.getByRole('link', { name: 'Log' }).press('Enter')
    await admin.getByRole('heading', { name: 'Today' }).waitFor()
    const about = admin.getByRole('combobox', { name: 'About what' })
    await about.selectOption('Sharing')
    await expect.poll(entries).toEqual([
      `${names.partner} joined ${project} of ${names.owner}, to view`,
      `${names.owner} made a link to ${project}, to view`,
    ])
    expect(await admin.getByRole('listitem').filter({ hasText: 'signed in' }).count()).toBe(0)

    await admin.getByRole('listitem').filter({ hasText: project }).first()
      .getByRole('link', { name: names.partner }).click()
    await admin.getByRole('heading', { name: names.partner }).waitFor()
    await admin.getByRole('link', { name: 'Their entries in the log' }).click()
    await expect.poll(entries).toEqual([
      `${names.partner} joined ${project} of ${names.owner}, to view`,
    ])
    // They signed in at the start.
    await admin.getByRole('listitem').filter({ hasText: 'signed in' }).first().waitFor()

    // Which one has chosen before is still there.
    await admin.goBack()
    await admin.goBack()
    await expect.poll(entries).toHaveLength(2)
    expect(await about.inputValue()).toBe('Sharing')
  })

  test('has the end of it as the administrator comes back to the page', async () => {
    await partner.request.delete(`${PROJECTS_URL}/${id}/membership`)
    await admin.evaluate(() => window.dispatchEvent(new Event('focus')))
    await expect.poll(entries).toEqual([
      `${names.partner} left ${project} of ${names.owner}`,
      `${names.partner} joined ${project} of ${names.owner}, to view`,
      `${names.owner} made a link to ${project}, to view`,
    ])
  })

  test('is not for anyone else', async () => {
    await partner.goto(`${SCAMPER_URL}/admin?page=log`)
    await partner.getByText('This page is only for the administrators').waitFor()
    expect(await partner.getByText(project).count()).toBe(0)
    expect((await partner.request.get(`${SCAMPER_URL}/api/v1/admin/log`)).status()).toBe(403)
  })
})
