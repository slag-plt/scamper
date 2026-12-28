// What the pages let programs do that somebody else wrote. The policy is in the Caddyfile.

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS, dismiss, FILES_URL, newComputer, openBrowser, openFile,
  putFile, SCAMPER_URL, signIn, start,
} from './scamper'

/** Each tries to run JavaScript in its own way. */
const PROGRAM = `(import html)
(tag "img" (list (pair "src" "x:") (pair "onerror" "window.ran = 'a handler'")))
(tag "script" "window.ran = 'a script'")
(tag "script" (list (pair "src" "/api/v1/fs/files/script.js")))
(tag "iframe" (list (pair "srcdoc" "<script>parent.ran = 'a page in the page'</script>")))
(tag "iframe" (list (pair "src" "javascript:parent.ran = 'an address'")))
(string-append "all of it" " is there")
`

const PAGES = [
  '', 'projects.html', 'labs.html', 'admin', 'docs.html', 'reference.html', 'search.html',
  'files.html', 'embed.html',
]

describe.each(BROWSERS)('the policy with %s', (browserName) => {
  let browser: Browser
  let page: Page

  beforeAll(async () => {
    browser = await openBrowser(browserName)
    page = await signIn(browser)
  })

  afterAll(async () => { await browser.close() })

  test('a program cannot run JavaScript', async () => {
    await start(page)
    await putFile(page, 'script.js', "window.ran = 'a file'")
    await putFile(page, 'policy.scm', PROGRAM)
    try {
      await start(page)
      await dismiss(page)
      await openFile(page, 'policy.scm')
      await page.getByText('all of it is there').waitFor()
      // Whatever runs does so when it is loaded, at the latest.
      await page.waitForTimeout(1000)
      expect(await page.evaluate(() => (window as { ran?: string }).ran)).toBeUndefined()
    } finally {
      for (const name of ['script.js', 'policy.scm']) {
        await page.request.delete(`${FILES_URL}/${name}`)
      }
    }
  })

  test('no page does anything that the policy forbids', async () => {
    const context = await newComputer(browser)
    const refused: string[] = []
    await context.exposeFunction('noteRefused', (what: string) => { refused.push(what) })
    await context.addInitScript(() => {
      document.addEventListener('securitypolicyviolation', (e) => {
        const { noteRefused } = window as unknown as { noteRefused: (what: string) => void }
        noteRefused(`${location.pathname}: ${e.violatedDirective} ${e.blockedURI}`)
      })
    })
    for (const address of PAGES) {
      const visit = await context.newPage()
      const answer = await visit.goto(`${SCAMPER_URL}/${address}`, { waitUntil: 'networkidle' })
      expect(answer?.headers()['content-security-policy']).toContain('script-src')
      await visit.close()
    }
    await context.close()
    expect(refused).toEqual([])
  })

  // WebKit has no files in the browser here; see `signIn`.
  test.skipIf(browserName === 'webkit')('files are saved as in an older Safari', async () => {
    const context = await newComputer(browser)
    await context.addInitScript(() => {
      // Saving takes a worker without it, which the policy has to allow.
      delete (FileSystemFileHandle.prototype as Partial<FileSystemFileHandle>).createWritable
    })
    const visit = await context.newPage()
    await visit.goto(SCAMPER_URL)
    await visit.locator('.loading').waitFor({ state: 'hidden' })
    await dismiss(visit)
    await visit.getByRole('button', { name: 'Create file' }).click()
    await visit.locator('dialog[open] input').fill('kept.scm')
    await visit.keyboard.press('Enter')
    await visit.getByRole('button', { name: 'Open kept.scm' }).waitFor()
    await visit.reload()
    await visit.getByRole('button', { name: 'Open kept.scm' }).waitFor()
    await context.close()
  })
})
