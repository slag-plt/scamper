import { enableAutoUnmount, mount } from '@vue/test-utils'
import { findByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { userEvent } from 'vitest/browser'

import ShareDialog from '../../../src/app/web/components/ShareDialog.vue'
import type { Sharing } from '../../../src/fs/projects'
import type { ServerProjects } from '../../../src/fs/server-projects'

// Most buttons of the dialog are gone, or cannot be pressed, once they have done what
// they are for. The focus must not go with them (#903). jsdom leaves it on a button
// that was disabled, so this needs a browser.

enableAutoUnmount(afterEach)

const member = (name: string) => ({ id: name, name, access: 'edit' as const })

let now: Sharing

/** Has the server answer later, with `change` made. */
const after = (change: Partial<Sharing>) => async () => {
  await new Promise((resolve) => setTimeout(resolve, 10))
  now = { ...now, ...change }
  return now
}

beforeEach(() => {
  now = { links: {}, members: [member('Ada'), member('Grace')] }
  const projects: Partial<ServerProjects> = {
    sharingOf: after({}),
    addLink: after({ links: { edit: 'secret' } }),
    removeLink: after({ links: {} }),
    removeMember: (_, id) =>
      after({ members: now.members.filter((each) => each.id !== id) })(),
    stopSharing: after({ links: {}, members: [] }),
  }
  mount(ShareDialog, {
    props: {
      project: { id: 'lab', name: 'lab 3' },
      projects: projects as ServerProjects,
      onChange: () => undefined,
      onProblem: (error) => { throw error },
    },
    attachTo: document.body,
  })
})

/** Presses the button called `name`, with the keyboard. */
async function press(name: string, group = document.body) {
  const button = await findByRole<HTMLButtonElement>(group, 'button', { name })
  await vi.waitFor(() => { expect(button.disabled).toBe(false) })
  button.focus()
  await userEvent.keyboard('{Enter}')
}

/** Waits until what has the focus is called `name`. */
const focusIsOn = (role: string, name: string) =>
  vi.waitFor(async () => {
    expect(document.activeElement).toBe(await findByRole(document.body, role, { name }))
  })

test('the focus goes to a new link, and back to the button for one once it ends', async () => {
  const toEdit = await findByRole(document.body, 'group', { name: 'Link to edit' })
  await press('Create link', toEdit)
  await focusIsOn('textbox', 'Link to edit')
  await press('End link', toEdit)
  await vi.waitFor(async () => {
    const create = await findByRole(toEdit, 'button', { name: 'Create link' })
    expect(document.activeElement).toBe(create)
  })
})

test('the focus goes to whoever else has it, or else to the button to leave', async () => {
  await press('Remove Ada')
  await focusIsOn('button', 'Remove Grace')
  await press('Remove Grace')
  await focusIsOn('button', 'Done')
})

test('the focus goes to the button to leave once nobody else has it', async () => {
  await press('Stop sharing')
  await focusIsOn('button', 'Done')
})
