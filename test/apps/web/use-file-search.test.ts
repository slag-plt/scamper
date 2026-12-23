import { flushPromises } from '@vue/test-utils'
import { effectScope, ref, shallowRef, type EffectScope } from 'vue'
import { afterEach, beforeEach, describe, expect, test } from 'vitest'
import {
  useFileSearch,
  type FileSearch,
} from '../../../src/app/web/composables/use-file-search'

const listing = (...names: string[]) =>
  names.map((name) => ({ name, preview: null, isDirectory: false }))

/** A read not answered yet. */
interface Read {
  name: string
  answer: (text: string) => void
  fail: () => void
}

// What a slow or failing server does to a search, which needs each read to be
// answered by hand.
describe('useFileSearch (#832)', () => {
  let scope: EffectScope
  let search: FileSearch
  let reads: Read[]
  const files = shallowRef(listing())
  const openFile = ref<string | null>(null)
  beforeEach(() => {
    files.value = listing('a.scm', 'b.scm')
    openFile.value = null
    reads = []
    scope = effectScope()
    scope.run(() => {
      search = useFileSearch({
        files: () => files.value,
        openFile: () => openFile.value,
        readFile: (name) =>
          new Promise((resolve, reject) => {
            reads.push({ name, answer: resolve, fail: () => { reject(new Error('no')) } })
          }),
      })
    })
  })

  afterEach(() => { scope.stop() })

  /** The next read, which has to be of the file `name`. */
  function read(name: string) {
    expect(reads.map((r) => r.name)).toContain(name)
    return reads.splice(reads.findIndex((r) => r.name === name), 1)[0]
  }

  async function answer(name: string, text: string) {
    read(name).answer(text)
    await flushPromises()
  }

  async function start(text: string, a: string, b: string) {
    search.text.value = text
    await flushPromises()
    await answer('a.scm', a)
    await answer('b.scm', b)
  }

  const found = () => search.matches.value.map((m) => m.file.name)

  test('is reading until every file has been looked into', async () => {
    search.text.value = 'map'
    await flushPromises()
    expect(search.reading.value).toBe(true)
    await answer('a.scm', '(map f)')
    expect(found()).toEqual(['a.scm'])
    expect(search.reading.value).toBe(true)
    await answer('b.scm', '')
    expect(search.reading.value).toBe(false)
  })

  test('a file being read again stays listed', async () => {
    await start('map', '(map f)', '')
    search.refresh()
    await flushPromises()
    expect(found()).toEqual(['a.scm'])
    expect(search.reading.value).toBe(false)
    await answer('a.scm', '(gone)')
    expect(found()).toEqual([])
  })

  test('an older read does not replace a later one', async () => {
    await start('map', '(map f)', '')
    search.refresh('a.scm')
    search.refresh('a.scm')
    const older = read('a.scm')
    await answer('a.scm', '(gone)')
    older.answer('(map f)')
    await flushPromises()
    expect(found()).toEqual([])
  })

  test('nor does one from before the search was cleared', async () => {
    search.text.value = 'map'
    await flushPromises()
    const older = read('a.scm')
    search.clear()
    await flushPromises()
    search.text.value = 'map'
    await flushPromises()
    older.answer('(map f)')
    await flushPromises()
    expect(found()).toEqual([])
  })

  test('a file that can no longer be read keeps the text it had', async () => {
    await start('map', '(map f)', '')
    search.refresh('a.scm')
    read('a.scm').fail()
    await flushPromises()
    expect(found()).toEqual(['a.scm'])
    expect(search.unread.value).toBe(0)
  })

  test('a name that comes back is another file', async () => {
    await start('map', '(map f)', '')
    files.value = listing('b.scm')
    await flushPromises()
    files.value = listing('a.scm', 'b.scm')
    await flushPromises()
    expect(found()).toEqual([])
    await answer('a.scm', '(new)')
    expect(found()).toEqual([])
  })

  test('the file left and the file opened are read again', async () => {
    openFile.value = 'a.scm'
    await flushPromises()
    await start('map', '(map f)', '(map g)')
    openFile.value = 'b.scm'
    await flushPromises()
    await answer('a.scm', '(edited)')
    await answer('b.scm', '(map h)')
    expect(found()).toEqual(['b.scm'])
    expect(reads).toEqual([])
  })

  describe('a new file that is opened', () => {
    async function create(name: string) {
      await start('map', '(map f)', '')
      // In this order: the drawer hears of a new file after the editor does.
      openFile.value = name
      await flushPromises()
      expect(search.text.value).toBe('map')
      files.value = listing('a.scm', 'b.scm', name)
      await flushPromises()
    }

    test('ends a search that hides it', async () => {
      await create('new.scm')
      await answer('new.scm', '; new.scm')
      expect(search.text.value).toBe('')
    })

    test('leaves one that finds its name', async () => {
      await create('map-2.scm')
      await answer('map-2.scm', '')
      expect(search.text.value).toBe('map')
      expect(found()).toEqual(['a.scm', 'map-2.scm'])
    })

    test('leaves one that finds its contents', async () => {
      await create('new.scm')
      await answer('new.scm', '(map h)')
      expect(search.text.value).toBe('map')
      expect(found()).toEqual(['a.scm', 'new.scm'])
    })

    test('ends one at once if it is an image', async () => {
      await create('cat.png')
      expect(search.text.value).toBe('')
    })
  })

  test('typing does not end a search that hides the open file', async () => {
    openFile.value = 'b.scm'
    await flushPromises()
    await start('map', '(map f)', '')
    expect(search.text.value).toBe('map')
    expect(found()).toEqual(['a.scm'])
  })
})
