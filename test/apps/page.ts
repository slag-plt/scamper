import { findAllByRole, findByRole, fireEvent, getByRole } from '@testing-library/dom'
import { expect, vi } from 'vitest'

// What the tests of the pages with a list have in common: buttons, menus and dialogs.

// jsdom has no such dialogs, which take the focus, and then give it back to what had it.
const openers = new WeakMap<HTMLDialogElement, Element | null>()
HTMLDialogElement.prototype.showModal = function () {
  openers.set(this, document.activeElement)
  this.setAttribute('open', '')
  this.querySelector('button')?.focus()
}
HTMLDialogElement.prototype.close = function () {
  if (!this.open) return
  this.removeAttribute('open')
  const opener = openers.get(this)
  if (opener instanceof HTMLElement) opener.focus()
  setTimeout(() => { this.dispatchEvent(new Event('close')) })
}

/** @returns what was done last, by the page */
export const status = () => getByRole(document.body, 'status').textContent

/** Waits until the page says `text`, in which a browser shows several spaces as one. */
export const says = (text: string) => vi.waitFor(() => {
  expect(document.body.textContent.replace(/\s+/g, ' ')).toContain(text)
})

export const button = (name: string | RegExp) => getByRole(document.body, 'button', { name })

/** Opens the menu of the row `name`. @returns what is in it */
export async function menuOf(name: string): Promise<string[]> {
  const opener = button(`Actions for ${name}`)
  opener.click()
  await vi.waitFor(() => { expect(opener.getAttribute('aria-expanded')).toBe('true') })
  return (await findAllByRole(document.body, 'menuitem')).map((item) => item.textContent)
}

/** Picks something in the menu of the row `name`. */
export async function pick(name: string, label: string) {
  await menuOf(name)
  getByRole(document.body, 'menuitem', { name: label }).click()
}

/** Answers the dialog `title`, after typing something. @returns what it says */
export async function answer(title: string | RegExp | undefined, confirm: string, typed?: string) {
  const dialog = await findByRole(document.body, 'dialog', { name: title })
  await vi.waitFor(() => { expect(dialog.hasAttribute('open')).toBe(true) })
  if (typed !== undefined) {
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: typed } })
  }
  getByRole(dialog, 'button', { name: confirm }).click()
  return dialog.textContent
}
