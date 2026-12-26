import { getAllByRole, getByRole, queryByRole } from '@testing-library/dom'
import { enableAutoUnmount, mount } from '@vue/test-utils'
import { afterEach, expect, test } from 'vitest'

import PeopleHere from '../../../src/app/web/components/PeopleHere.vue'

enableAutoUnmount(afterEach)

function show(...names: string[]) {
  const people = names.map((name) =>
    ({ id: name, name, color: 'rgb(160, 0, 0)', colorLight: 'rgb(255, 0, 0)' }))
  mount(PeopleHere, { props: { people }, attachTo: document.body })
}

const said = () =>
  getAllByRole(getByRole(document.body, 'list', { name: 'Also in this file' }), 'listitem')
    .map(({ textContent }) => textContent.trim())

test('nobody else is no list', () => {
  show()
  expect(queryByRole(document.body, 'list')).toBeNull()
})

test('up to three are named, each in the color of their cursor', () => {
  show('Ada', 'Ben', 'Grace')
  expect(said()).toEqual(['Ada', 'Ben', 'Grace'])
  expect(getAllByRole(document.body, 'listitem')[0].style.background).toBe('rgb(160, 0, 0)')
})

test('of more, two are named, and the others are in a number that has their names', () => {
  show('Ada', 'Ben', 'Grace', 'Zoe')
  expect(said().slice(0, 2)).toEqual(['Ada', 'Ben'])
  const more = getAllByRole(document.body, 'listitem')[2]
  expect(more.title).toBe('Grace, Zoe')
  // The number is for the eyes only.
  expect(more.querySelector('[aria-hidden="true"]')?.textContent).toBe('+2')
  expect(more.querySelector(':not([aria-hidden])')?.textContent).toBe('Grace, Zoe')
})
