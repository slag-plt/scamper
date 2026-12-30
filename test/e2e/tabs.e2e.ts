// Two tabs with the files of the browser: only one at a time works with them, and whoever
// goes on in the other one loses nothing.

import type { BrowserContext, Page } from 'playwright'
import { expect, test } from 'vitest'

import {
  createFile, dismiss, isLoaded, onComputerWithDisk, openFile, openIde, shows, type,
} from './scamper'
import { SCAMPER_URL } from './server'

const useHere = (page: Page) => page.getByRole('button', { name: 'Use Scamper here' })
const dialog = (page: Page, name: string) => page.getByRole('dialog', { name })

const OPEN = 'Scamper is open in another tab'
const MOVED = 'You are using Scamper in another tab'
const NEW = '; lab.scm\n\n'

/** @returns a tab with an open file, and a second one that says so */
async function openTwo(computer: BrowserContext, tab?: Page): Promise<[Page, Page]> {
  const first = await openIde(computer, tab)
  await createFile(first, 'lab.scm')
  const second = await computer.newPage()
  await second.goto(SCAMPER_URL)
  await dialog(second, OPEN).waitFor()
  return [first, second]
}

/** Goes on in `page`, and opens the file there. */
async function goOnIn(page: Page): Promise<void> {
  await useHere(page).click()
  await dialog(page, OPEN).or(dialog(page, MOVED)).waitFor({ state: 'hidden' })
  await isLoaded(page)
  await dismiss(page)
  await openFile(page, 'lab.scm')
}

/** @returns what lets `page` save again, which fails until then as with a full storage */
async function fillStorage(page: Page): Promise<() => Promise<void>> {
  await page.evaluate(() => {
    const save = Reflect.get(FileSystemFileHandle.prototype, 'createWritable')
    Object.assign(window, { isFull: true })
    FileSystemFileHandle.prototype.createWritable = function (...options) {
      return 'isFull' in window
        ? Promise.reject(new DOMException('full', 'QuotaExceededError'))
        : save.apply(this, options)
    }
  })
  return () => page.evaluate(() => { Reflect.deleteProperty(window, 'isFull') })
}

test('the second tab goes on with what was typed in the first, and back', () =>
  onComputerWithDisk(async (computer) => {
    const [first, second] = await openTwo(computer)
    await type(first, 3, '"one"')
    await goOnIn(second)
    await shows(second, `${NEW}"one"`)
    await dialog(first, MOVED).getByText('Your work is saved.').waitFor()

    await type(second, 3, ' "two"')
    await goOnIn(first)
    await shows(first, `${NEW}"one" "two"`)
    await dialog(second, MOVED).waitFor()
  }))

test('nothing behind the dialog can be reached with the keyboard', () =>
  onComputerWithDisk(async (computer) => {
    const [, second] = await openTwo(computer)
    await second.evaluate(() => {
      document.querySelector('dialog[open]')?.addEventListener('close', () => {
        Object.assign(window, { wasShut: true })
      })
    })
    for (let i = 0; i < 4; i++) {
      await second.keyboard.press('Escape')
      await second.keyboard.press('Tab')
      expect(await second.evaluate(() =>
        document.activeElement === document.body ||
        document.activeElement?.closest('dialog') !== null)).toBe(true)
    }
    await dialog(second, OPEN).waitFor()
    // Not even for a moment, as by a browser after a few times Esc.
    expect(await second.evaluate(() => 'wasShut' in window)).toBe(false)
  }))

test('it goes on by itself once the first tab is closed', () =>
  onComputerWithDisk(async (computer) => {
    const [first, second] = await openTwo(computer)
    await first.close()
    await dialog(second, OPEN).waitFor({ state: 'hidden' })
    await isLoaded(second)
    await dismiss(second)
    await openFile(second, 'lab.scm')
    await shows(second, NEW)
  }))

test('a tab that cannot save keeps the files, with what was typed', () =>
  onComputerWithDisk(async (computer) => {
    const [first, second] = await openTwo(computer)
    await fillStorage(first)
    await type(first, 3, '"mine"')
    await useHere(second).click()
    await dialog(second, OPEN).getByText('The other tab could not save lab.scm.').waitFor()
    await shows(first, `${NEW}"mine"`)
    expect(await dialog(first, MOVED).count()).toBe(0)
  }))

test('the old text of a tab that does not answer never replaces the new one', () =>
  onComputerWithDisk(async (computer) => {
    // As one that the browser has frozen: it hears nothing, and says nothing.
    const deaf = await computer.newPage()
    await deaf.addInitScript(() => {
      Object.defineProperty(BroadcastChannel.prototype, 'onmessage', { set: () => undefined })
    })
    const [first, second] = await openTwo(computer, deaf)
    const empty = await fillStorage(first)
    await type(first, 3, '"old"')
    await goOnIn(second)
    await shows(second, NEW)
    await dialog(first, MOVED).getByText('with the newest version').waitFor()

    await empty()
    await type(second, 3, '"new"')
    // Longer than it takes until a file is saved by itself.
    await second.waitForTimeout(4000)
    await first.close()
    await second.reload()
    await isLoaded(second)
    await openFile(second, 'lab.scm')
    await shows(second, `${NEW}"new"`)
  }))
