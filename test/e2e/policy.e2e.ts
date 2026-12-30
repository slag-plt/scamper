// What the pages let programs do that somebody else wrote. The policy is in the Caddyfile.

import { expect, test } from 'vitest'

import {
  createFile, dismiss, isLoaded, newComputer, onComputerWithDisk, signIn, startWith, type,
} from './scamper'
import { fileUrl, putFile, SCAMPER_URL, student } from './server'

/** Each tries to run JavaScript in its own way. */
const programWith = (scriptUrl: string) => `(import html)
(tag "img" (list (pair "src" "x:") (pair "onerror" "window.ran = 'a handler'")))
(tag "script" "window.ran = 'a script'")
(tag "script" (list (pair "src" "${scriptUrl}")))
(tag "iframe" (list (pair "srcdoc" "<script>parent.ran = 'a page in the page'</script>")))
(tag "iframe" (list (pair "src" "javascript:parent.ran = 'an address'")))
(string-append "all of it" " is there")
`

const PAGES = [
  '', 'projects.html', 'labs.html', 'admin', 'docs.html', 'reference.html', 'search.html',
  'files.html', 'embed.html',
]

test('a program cannot run JavaScript', async () => {
  const page = await signIn(student(1))
  await putFile(page, 'script.js', "window.ran = 'a file'")
  const program = programWith(await fileUrl(page, 'script.js'))
  await putFile(page, 'policy.scm', program)
  await startWith(page, 'policy.scm', program)
  await page.getByText('all of it is there').waitFor()
  // Whatever runs does so when it is loaded, at the latest.
  await page.waitForTimeout(1000)
  expect(await page.evaluate(() => (window as { ran?: string }).ran)).toBeUndefined()
})

// A page in the page could take the keys from a dialog, whatever that does (#1005).
test('nothing of a program is on the page while someone signs in', () => onComputerWithDisk(async (computer) => {
  const page = await computer.newPage()
  await page.goto(SCAMPER_URL)
  await isLoaded(page)
  await dismiss(page)
  await createFile(page, 'frame.scm')
  await type(page, 1, '\n(import html)\n(tag "iframe" (list (pair "srcdoc" "a frame"')
  const frame = page.locator('iframe')
  await frame.waitFor()
  await page.getByRole('button', { name: 'Open a REPL' }).click()
  const repl = page.getByRole('region', { name: 'REPL' })
  const place = await repl.boundingBox()

  await page.getByRole('button', { name: /^Sign in/ }).first().click()
  const dialog = page.getByRole('dialog', { name: 'Sign in to Scamper' })
  await dialog.waitFor()
  expect([await frame.count(), await repl.count()]).toEqual([0, 0])
  await dialog.getByLabel('Password').click()
  await page.keyboard.type('not a password')
  expect(await dialog.getByLabel('Password').inputValue()).toBe('not a password')

  // All of it is back afterwards, where it was.
  await dialog.getByRole('button', { name: 'Keep working in this browser instead' }).click()
  await frame.waitFor()
  expect(await repl.boundingBox()).toEqual(place)
  await type(page, 1, ' and more')
  await page.getByText('; frame.scm and more').waitFor()
}))

test('no page does anything that the policy forbids', async () => {
  const computer = await newComputer()
  const refused: string[] = []
  await computer.exposeFunction('noteRefused', (what: string) => { refused.push(what) })
  await computer.addInitScript(() => {
    document.addEventListener('securitypolicyviolation', (e) => {
      const { noteRefused } = window as unknown as { noteRefused: (what: string) => void }
      noteRefused(`${location.pathname}: ${e.violatedDirective} ${e.blockedURI}`)
    })
  })
  for (const address of PAGES) {
    const visit = await computer.newPage()
    const answer = await visit.goto(`${SCAMPER_URL}/${address}`, { waitUntil: 'networkidle' })
    expect(answer?.headers()['content-security-policy']).toContain('script-src')
    await visit.close()
  }
  await computer.close()
  expect(refused).toEqual([])
})
