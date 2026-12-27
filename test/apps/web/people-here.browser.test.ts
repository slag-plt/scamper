import { enableAutoUnmount, mount } from '@vue/test-utils'
import { afterEach, beforeAll, expect, test } from 'vitest'

import PeopleHere from '../../../src/app/web/components/PeopleHere.vue'

// Only a browser has the stylesheet, and knows how wide something is.

enableAutoUnmount(afterEach)

beforeAll(async () => {
  const styles = document.createElement('link')
  styles.rel = 'stylesheet'
  styles.href = '/css/fontawesome.css'
  const loaded = new Promise((resolve) => { styles.onload = resolve })
  document.head.append(styles)
  await loaded
})

test('of the people after the first ones, only their number is in sight', () => {
  const people = ['Ada', 'Ben', 'Grace Hopper', 'Dmitri Volkov'].map((name) =>
    ({ id: name, name, color: 'rgb(160, 0, 0)', colorLight: 'rgb(255, 0, 0)' }))
  mount(PeopleHere, { props: { people }, attachTo: document.body })
  const more = document.querySelector('.more')
  expect(more?.textContent).toContain('Dmitri Volkov')
  expect(more?.getBoundingClientRect().width).toBeLessThan(45)
})
