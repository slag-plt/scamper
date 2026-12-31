import { mount } from '@vue/test-utils'
import { effectScope, nextTick, ref, shallowRef, type EffectScope } from 'vue'
import { afterEach, beforeEach, describe, expect, test } from 'vitest'
import NewsMark from '../../../src/app/web/components/NewsMark.vue'
import { useOutputNews } from '../../../src/app/web/composables/use-output-news'
import type { OutputResults } from '../../../src/app/web/composables/use-output-pane'
import type { Value } from '../../../src/lpm'
import { ScamperError } from '../../../src/lpm/error'
import { initialize } from '../../../src/scamper'
import { runProgramValues } from '../../harness'

await initialize()

const results = shallowRef<OutputResults>()
const isShown = ref(false)
let scope: EffectScope
let news: ReturnType<typeof useOutputNews>

beforeEach(() => {
  results.value = { values: [], errors: 0, isComplete: true }
  isShown.value = false
  scope = effectScope()
  scope.run(() => { news = useOutputNews(() => results.value, () => isShown.value) })
})
afterEach(() => { scope.stop() })

/** Has a run print `values`, of which it may have more to come. */
async function print(values: Value[], isComplete = true) {
  const errors = values.filter((value) => value instanceof Error).length
  results.value = { values, errors, isComplete }
  await nextTick()
}

/** Has a run start over, and print `values`. */
async function rerun(values: Value[]) {
  await print([], false)
  await print(values)
}

/** Looks at the output, and leaves it again. */
async function look() {
  isShown.value = true
  await nextTick()
  expect(news.value).toBeNull()
  isShown.value = false
  await nextTick()
}

const error = () => new ScamperError('Runtime', 'x')

describe('what is new in an output that is out of sight', () => {
  test('its first results are, until someone looks', async () => {
    await rerun([1, 2])
    expect(news.value).toEqual({ errors: 0 })
    await look()
    expect(news.value).toBeNull()
  })

  test('the same results again are not', async () => {
    await rerun([1, 2])
    await look()
    await rerun([1, 2])
    expect(news.value).toBeNull()
  })

  test.each([
    ['another value', [1, 3]],
    ['one more', [1, 2, 3]],
    ['one fewer', [1]],
  ])('%s is', async (_, values) => {
    await rerun([1, 2])
    await look()
    await rerun(values)
    expect(news.value).toEqual({ errors: 0 })
  })

  test('nothing is, once the results are again those that were seen', async () => {
    await rerun([1])
    await look()
    await rerun([2])
    await rerun([1])
    expect(news.value).toBeNull()
  })

  test('a program that prints nothing has nothing new', async () => {
    await rerun([1])
    await look()
    await rerun([])
    expect(news.value).toBeNull()
  })

  test('errors are after every run, but not after a look at them', async () => {
    await rerun([1, error(), error()])
    expect(news.value).toEqual({ errors: 2 })
    await look()
    expect(news.value).toBeNull()
    await rerun([1, error(), error()])
    expect(news.value).toEqual({ errors: 2 })
    await rerun([1, error()])
    expect(news.value).toEqual({ errors: 1 })
  })

  test('nothing is while the output is on screen', async () => {
    isShown.value = true
    await rerun([1, error()])
    expect(news.value).toBeNull()
  })

  test('the mark stays as it is while the program runs again', async () => {
    await rerun([1, error()])
    await print([], false)
    expect(news.value).toEqual({ errors: 1 })
    await print([1], false)
    expect(news.value).toEqual({ errors: 1 })
  })

  test('a run that goes on is not waited for if it has printed more', async () => {
    await rerun([1])
    await look()
    await print([], false)
    await print([1], false)
    expect(news.value).toBeNull()
    await print([1, 2], false)
    expect(news.value).toEqual({ errors: 0 })
  })

  test('what is added to a run that was seen halfway is', async () => {
    const values: Value[] = [1]
    isShown.value = true
    await print(values, false)
    await look()
    values.push(2)
    await print(values)
    expect(news.value).toEqual({ errors: 0 })
  })

  test.each([
    ['a list', '(list 1 "a" #\\b)'],
    ['a picture', '(import image)\n(beside (circle 20 "solid" "red") (square 20 "solid" "blue"))'],
    ['music', '(import music)\n(note 60 qn)'],
  ])('%s that is made again is not', async (_, src) => {
    const first = await runProgramValues(src)
    expect(first).toHaveLength(1)
    await rerun(first)
    await look()
    await rerun(await runProgramValues(src))
    expect(news.value).toBeNull()
  })
})

test.each([[0, 'new results'], [1, '1 error'], [3, '3 errors']])(
  'a mark for %i errors is read as "%s"', (errors, words) => {
    const wrapper = mount(NewsMark, { props: { news: { errors } } })
    expect(wrapper.get('.sr-only').text()).toBe(words)
  },
)
