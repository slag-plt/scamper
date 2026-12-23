import { describe, expect, test } from 'vitest'
import { UnionFind } from '../../src/lpm/union-find.js'

describe('UnionFind', () => {
  test('starts with each value in a set of its own', () => {
    const sets = new UnionFind<string>()
    expect(sets.find('a')).toBe('a')
    expect(sets.find('b')).toBe('b')
  })

  test('union says whether it joined two sets', () => {
    const sets = new UnionFind<string>()
    expect(sets.union('a', 'a')).toBe(false)
    expect(sets.union('a', 'b')).toBe(true)
    expect(sets.union('b', 'a')).toBe(false)
  })

  test('values are in the same set through others, and only then', () => {
    const sets = new UnionFind<string>()
    sets.union('a', 'b')
    sets.union('c', 'd')
    expect(sets.find('a')).not.toBe(sets.find('c'))
    sets.union('b', 'c')
    expect(sets.find('a')).toBe(sets.find('d'))
    expect(sets.union('a', 'd')).toBe(false)
    expect(sets.find('e')).toBe('e')
  })

  test('tells objects apart by identity', () => {
    const [x, y, z] = [{}, {}, {}]
    const sets = new UnionFind<object>()
    sets.union(x, y)
    expect(sets.find(x)).toBe(sets.find(y))
    expect(sets.find(x)).not.toBe(sets.find(z))
  })

  test('agrees with a set kept by hand, however the values are joined', () => {
    const n = 40
    const sets = new UnionFind<number>()
    const label = Array.from({ length: n }, (_, i) => i)
    for (let i = 0; i < 60; i++) {
      const [x, y] = [(i * 7) % n, (i * i * 3 + 5) % n]
      const [from, to] = [label[x], label[y]]
      expect(sets.union(x, y)).toBe(from !== to)
      label.forEach((l, j) => { if (l === from) label[j] = to })
      for (let j = 0; j < n; j++) {
        expect(sets.find(j) === sets.find(x)).toBe(label[j] === label[x])
      }
    }
  })
})
