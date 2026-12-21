import { describe, expect, test } from 'vitest'
import { deserializeProg } from '../../src/lpm'
import { librarySources } from '../../src/lib/generated/sources'
import { compileLibrary, programsModule } from '../../src/lib/precompile'
import { compile } from '../../src/scheme'

// The standard library as a production build ships it, precompiled (#489).
// Development and tests load the same serialized programs, compiled on the
// spot, so the rest of the suite already runs on them; these check the
// programs themselves and the generated module.

describe('every library survives the serialized form', () => {
  test.for(librarySources)('%s', async ([name, src]) => {
    const { prog } = await compile(src, {
      insertContracts: true,
      allowInternalNames: name === 'runtime',
    })
    expect(deserializeProg(await compileLibrary(name, src))).toEqual(prog)
  })
})

test('the generated module reads back as every library, compiled', async () => {
  const text = await programsModule(librarySources)
  const entries = JSON.parse(text.slice(text.indexOf('= [') + 2)) as [string, string][]
  expect(entries.map(([name]) => name)).toEqual(librarySources.map(([name]) => name))
  for (const [name, program] of entries) {
    const src = librarySources.find(([n]) => n === name)?.[1] ?? ''
    expect(program, name).toBe(await compileLibrary(name, src))
  }
})
