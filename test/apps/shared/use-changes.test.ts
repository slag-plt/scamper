import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { h, ref } from 'vue'

import type { Account } from '../../../src/app/shared/use-account'
import { useChanges } from '../../../src/app/shared/use-changes'
import ModalHost from '../../../src/app/web/components/ModalHost.vue'
import { Turns } from '../../../src/app/web/turns'
import { query } from '../../dom'
import { answer } from '../page'

// Where the focus goes after something in a list was changed (#898).

const account = { askToSignInAgain: vi.fn() } as unknown as Account
const rows = ref<string[]>([])
/** What the list has once it is asked for again. */
let next: string[]
let changes: ReturnType<typeof useChanges>
let unmount: () => void

beforeEach(() => {
  rows.value = ['a', 'b']
  const page = mount({
    setup() {
      const refresh = () => {
        rows.value = next
        return Promise.resolve()
      }
      changes = useChanges(account, new Turns(), refresh, () => query(document, '#stays'))
      return () => [
        h('button', { id: 'stays' }),
        rows.value.map((row) => h('button', { id: row, key: row })),
        h(ModalHost),
      ]
    },
  }, { attachTo: document.body })
  unmount = () => { page.unmount() }
  query(document, '#a').focus()
})

afterEach(() => { unmount() })

const focused = () => document.activeElement?.id

test('it goes to a button that stays if its row is gone', async () => {
  next = ['b']
  await changes.change('Deleting a', () => Promise.resolve())
  expect(focused()).toBe('stays')
})

test('it stays where it is, or where one puts it meanwhile', async () => {
  next = ['a', 'b']
  await changes.change('Renaming a', () => Promise.resolve())
  expect(focused()).toBe('a')
  next = ['b']
  await changes.change('Deleting a', () => {
    query(document, '#b').focus()
    return Promise.resolve()
  })
  expect(focused()).toBe('b')
})

// Which would scroll back to that button.
test.each(['works', 'fails'])(
  'it goes nowhere if one clicks on the page meanwhile, and the change %s',
  async (how) => {
    next = ['a', 'b']
    const changing = changes.change('Renaming a', async () => {
      query(document, '#a').blur()
      await Promise.resolve()
      if (how === 'fails') throw new Error('No')
    })
    if (how === 'fails') await answer('Renaming a did not work', 'OK')
    await changing
    expect(document.activeElement).toBe(document.body)
  },
)
