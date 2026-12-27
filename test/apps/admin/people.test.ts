import { expect, test } from 'vitest'

import { peopleIn, tableOf, withoutLines } from '../../../src/app/admin/people'

/** @returns the address and the name in a line that can be read */
function personIn(line: string) {
  const [{ email, name, problem }] = peopleIn(line)
  expect(problem).toBeNull()
  return [email, name]
}

test('people are found, with the numbers of their lines', () => {
  expect(peopleIn('ada@example.edu, Ada\r\n \n,,\n\t\nBen@Example.edu\tBen')).toEqual([
    { line: 1, email: 'ada@example.edu', name: 'Ada', problem: null },
    { line: 5, email: 'ben@example.edu', name: 'Ben', problem: null },
  ])
  expect(peopleIn(' \n')).toEqual([])
  expect(withoutLines('a\nb\n\nc', [2, 4])).toBe('a\n')
})

test.each([
  ['typed', ' ada@example.edu ,  Marsh, Ada, Jr. '],
  ['typed, with quotes', 'ada@example.edu, "Marsh, Ada, Jr."'],
  ['typed, with commas at the end', 'ada@example.edu, Marsh, Ada, Jr.,, ,'],
  ['from a spreadsheet', 'ada@example.edu\tMarsh, Ada, Jr.\t\t'],
  ['from a spreadsheet, the name first', 'Marsh, Ada, Jr.\tada@example.edu'],
  ['from a CSV file', 'ada@example.edu,"Marsh, Ada, Jr.",,'],
  ['from a CSV file, the name first', '"Marsh, Ada, Jr.",ada@example.edu'],
  ['from a CSV file, all in quotes', '"ada@example.edu","Marsh, Ada, Jr.",""'],
])('a name can have commas: %s', (_, line) => {
  expect(personIn(line)).toEqual(['ada@example.edu', 'Marsh, Ada, Jr.'])
})

test('a name can have quotes, and come first', () => {
  expect(personIn('ada@example.edu, Ada "Countess" Lovelace'))
    .toEqual(['ada@example.edu', 'Ada "Countess" Lovelace'])
  expect(personIn('ada@example.edu\t"Ada ""Countess"" Lovelace"'))
    .toEqual(['ada@example.edu', 'Ada "Countess" Lovelace'])
  expect(personIn('Ada Lovelace, ada@example.edu')).toEqual(['ada@example.edu', 'Ada Lovelace'])
})

// Or there would be an account with that in its name, which nobody notices.
test.each([
  ['a spreadsheet', 'ada@example.edu\tAda\tCS 151'],
  ['a spreadsheet, without the name', 'ada@example.edu\t\tCS 151'],
  ['a CSV file', 'ada@example.edu,Ada,CS151'],
  ['a CSV file, with quotes', '"Marsh, Ada",ada@example.edu,CS151'],
])('a line of %s cannot have a third column', (_, line) => {
  expect(peopleIn(line)[0].problem).toContain('There are more than two columns')
})

test('the server says no to the rest', () => {
  expect(personIn('eve@example.edu')).toEqual(['eve@example.edu', ''])
  expect(personIn('eve@example.edu, ')).toEqual(['eve@example.edu', ''])
  expect(personIn('Name\tAddress')).toEqual(['name', 'Address'])
  expect(personIn('Marsh, Eve, eve@example.edu')).toEqual(['eve, eve@example.edu', 'Marsh'])
})

test('what one downloads can be pasted again, without the passwords', () => {
  const people = [{ name: 'Marsh, Cleo', email: 'c@example.edu' }, { name: 'Zoë', email: 'z@example.edu' }]
  const table = (password: string) =>
    tableOf(people.map((person) => ({ ...person, password })), ',').split('\r\n').slice(1)
  expect(table('').map(personIn)).toEqual([['c@example.edu', 'Marsh, Cleo'], ['z@example.edu', 'Zoë']])
  for (const { problem } of peopleIn(table('secret').join('\n'))) expect(problem).not.toBeNull()
})

test('a spreadsheet does not take a name for a formula', () => {
  const person = (name: string) => ({ name, email: 'a@example.edu', password: 'secret' })
  const people = ['=HYPERLINK("http://example.com")', '+1', '-1', '@SUM(A1)', 'Marsh, Cleo', 'Zoë']
  expect(tableOf(people.map(person), ',').split('\r\n')).toEqual([
    'Name,Address,Password',
    '"\'=HYPERLINK(""http://example.com"")",a@example.edu,secret',
    '"\'+1",a@example.edu,secret',
    '"\'-1",a@example.edu,secret',
    '"\'@SUM(A1)",a@example.edu,secret',
    '"Marsh, Cleo",a@example.edu,secret',
    'Zoë,a@example.edu,secret',
  ])
  expect(tableOf([person('=1')], '\t')).toBe('Name\tAddress\tPassword\r\n"\'=1"\ta@example.edu\tsecret')
})
