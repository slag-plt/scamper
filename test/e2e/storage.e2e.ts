// Where files are kept: on the server for whoever is signed in, and otherwise in the
// browser, or only in the page if the browser keeps none.

import type { BrowserContext, Page } from 'playwright'
import { expect, test } from 'vitest'

import {
  BROWSER, createFile, createProject, dismiss, isLoaded, isSaved, newComputer,
  onComputerWithDisk, openFile, pickFor, projectShown, shows, signInByHand, start, type,
} from './scamper'
import {
  personWithoutPage, putFile, removeFiles, SCAMPER_URL, scratchOf, signInWith, storedIn, student,
} from './server'

const STUDENT = student(1)

/** @returns the text of all files that the browser keeps for the site, without folders */
const filesInBrowser = (page: Page): Promise<Record<string, string>> =>
  page.evaluate(async () => {
    const filesIn = async (folder: FileSystemDirectoryHandle): Promise<[string, string][]> => {
      const files: [string, string][] = []
      // TypeScript does not know yet that one can go through a folder.
      const { values } = folder as unknown as { values: () => AsyncIterable<FileSystemHandle> }
      for await (const entry of values.call(folder)) {
        if (entry.kind === 'directory') {
          files.push(...await filesIn(entry as FileSystemDirectoryHandle))
        } else {
          files.push([entry.name, await (await (entry as FileSystemFileHandle).getFile()).text()])
        }
      }
      return files
    }
    return Object.fromEntries(await filesIn(await navigator.storage.getDirectory()))
  })

/** Waits until the browser has a file, which the page does not say. */
const isInBrowser = (page: Page, name: string, text: string) =>
  expect.poll(() => filesInBrowser(page)).toMatchObject({ [name]: text })

/** @returns a page with the IDE, for someone who is not signed in */
async function openIde(computer: BrowserContext): Promise<Page> {
  const page = await computer.newPage()
  await page.goto(SCAMPER_URL)
  await isLoaded(page)
  await dismiss(page)
  return page
}

test('files of whoever is signed in are on the server, and none is in the browser', () =>
  onComputerWithDisk(async (computer) => {
    expect(await signInWith(computer.request, STUDENT)).toBe(200)
    const page = await computer.newPage()
    await start(page)
    await dismiss(page)
    await createFile(page, 'mine.scm')
    await type(page, 1, ' and more')
    await isSaved(page)
    expect(await storedIn(page, 'mine.scm')).toBe('; mine.scm and more\n\n')
    expect(await filesInBrowser(page)).toEqual({})
  }))

test.each([
  ['as of now', true],
  // Which saves in a worker, so the policy has to allow that.
  ['as in an older Safari', false],
])('files of whoever is not are in the browser, saved %s', (_, canWrite) =>
  onComputerWithDisk(async (computer) => {
    if (!canWrite) {
      await computer.addInitScript(() => {
        delete (FileSystemFileHandle.prototype as Partial<FileSystemFileHandle>).createWritable
      })
    }
    const page = await openIde(computer)
    await createFile(page, 'mine.scm')
    await type(page, 1, ' and more')
    await isInBrowser(page, 'mine.scm', '; mine.scm and more\n\n')
    await page.reload()
    await openFile(page, 'mine.scm')
    await shows(page, '; mine.scm and more\n\n')
  }))

test('a site without a server is not asked for one', () =>
  onComputerWithDisk(async (computer) => {
    const asked: string[] = []
    await computer.route('**/config.json', (route) => route.fulfill({ status: 404 }))
    await computer.route('**/api/**', (route) => {
      asked.push(route.request().url())
      return route.abort()
    })
    const page = await openIde(computer)
    await createFile(page, 'mine.scm')
    await isInBrowser(page, 'mine.scm', '; mine.scm\n\n')
    await page.goto(`${SCAMPER_URL}/projects.html`)
    await page.getByRole('link', { name: 'Scratch' }).click()
    await page.getByRole('button', { name: 'Open mine.scm' }).waitFor()
    expect(await page.getByRole('button', { name: 'Sign in' }).count()).toBe(0)
    expect(asked).toEqual([])
  }))

test('projects of a browser are left and found again', () =>
  onComputerWithDisk(async (computer) => {
    const page = await computer.newPage()
    await page.goto(`${SCAMPER_URL}/projects.html`)
    await createProject(page, 'Lab 3')
    await isLoaded(page)
    await dismiss(page)
    await createFile(page, 'lab.scm')
    await type(page, 1, ' and more')
    // At once, so before the file is saved by itself.
    await page.getByRole('link', { name: 'Projects' }).click()
    // Which only works if the page that was left has let go of them.
    await pickFor(page, 'Lab 3', 'Rename…')
    await page.getByRole('dialog').getByRole('textbox').fill('Lab 4')
    await page.keyboard.press('Enter')
    await page.getByRole('link', { name: 'Lab 4' }).click()
    await openFile(page, 'lab.scm')
    await shows(page, '; lab.scm and more\n\n')
  }))

test('projects of a browser are copied when one signs in', () =>
  onComputerWithDisk(async (computer) => {
    const page = await computer.newPage()
    await page.goto(`${SCAMPER_URL}/projects.html`)
    await createProject(page, 'Before')
    await isLoaded(page)
    await dismiss(page)
    await createFile(page, 'main.scm')

    await page.getByRole('link', { name: 'Projects' }).click()
    // The page that is left has a button to sign in too.
    await page.waitForURL('**/projects.html')
    await page.getByRole('button', { name: 'Sign in' }).click()
    await signInByHand(page, STUDENT)
    await page.getByText('the project Before saved in this browser').waitFor()
    await page.getByRole('button', { name: 'Copy', exact: true }).click()
    await page.getByText('Your account has the project Before now').waitFor()
    await page.keyboard.press('Escape')
    await page.getByRole('link', { name: 'Before' }).click()
    await page.getByRole('button', { name: 'Open main.scm' }).waitFor()

    // The browser still has its own, which the page for a stuck browser shows.
    await page.goto(`${SCAMPER_URL}/files.html`)
    await page.getByRole('heading', { name: 'Project Before' }).waitFor()
    await page.getByRole('button', { name: 'Download main.scm in Before' }).waitFor()
  }))

test('files that are only in the page are taken along when one signs in (#915)', async () => {
  const COPY = 'lab (from this browser).scm'
  const account = await personWithoutPage(STUDENT)
  await removeFiles(account, COPY)
  await putFile(account, 'lab.scm', '; of the account')

  const computer = await newComputer()
  // As in Firefox's private windows. Those of Safari are what WebKit has here anyway.
  if (BROWSER !== 'webkit') {
    await computer.addInitScript(() => {
      StorageManager.prototype.getDirectory = () =>
        Promise.reject(new DOMException('No storage here', 'SecurityError'))
    })
  }
  const page = await computer.newPage()
  const asked: string[] = []
  page.on('dialog', (dialog) => {
    asked.push(dialog.type())
    void dialog.accept()
  })
  const begin = async () => {
    await page.goto(SCAMPER_URL)
    await page.getByRole('button', { name: 'Work without saving' }).click()
    await page.getByText('Your files are only in this page.').waitFor()
    await isLoaded(page)
    await dismiss(page)
    await createFile(page, 'lab.scm')
  }
  await begin()
  await page.reload()
  expect(asked).toEqual(['beforeunload'])
  await page.getByRole('button', { name: 'Work without saving' }).waitFor()

  await begin()
  await type(page, 1, ' from the page')
  await page.getByRole('button', { name: 'Sign in to save your files' }).click()
  await signInByHand(page, STUDENT)
  // The account has its own.
  await page.getByText(`lab.scm -> ${COPY}`).waitFor()
  await page.getByRole('button', { name: 'OK' }).click()
  await page.getByRole('button', { name: `Open ${COPY}` }).waitFor()
  expect(projectShown(page)).toBe(await scratchOf(account))
  expect(asked).toEqual(['beforeunload'])
  expect(await storedIn(account, COPY)).toBe('; lab.scm from the page\n\n')
  await computer.close()
})
