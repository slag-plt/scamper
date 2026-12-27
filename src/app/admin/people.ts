import Papa from 'papaparse'

import type { Person } from '../../fs/admin'

// People as text: those to add, and their passwords. Free of the DOM, so that it tests by
// itself.

/** Someone whom one has written. */
export interface Written extends Person {
  /** The number of their line. */
  line: number
  /** Why the line cannot be read, or null if it can. */
  problem: string | null
}

const TOO_MANY = 'There are more than two columns: only an address and a name can be here. ' +
  'If the name has a comma, put it in quotes.'

/**
 * @param line is from a spreadsheet, with tabs, from a CSV file, or typed as an address, a
 *        comma and a name. Only typed commas have a space after them, and only there can a
 *        name have more of them without being in quotes.
 * @returns what is in its cells, without empty ones at the end
 */
function cellsIn(line: string): string[] {
  const hasTabs = line.includes('\t')
  const hasQuotedCell = /(^|,)\s*"/.test(line)
  if (!hasTabs && !hasQuotedCell && /,\s/.test(line)) {
    const typed = line.replace(/[\s,]+$/, '')
    const [first] = typed.split(',', 1)
    return [first.trim(), typed.slice(first.length + 1).trim()]
  }
  const cells = Papa.parse<string[]>(
    // Papa takes quotes for such only where a cell begins.
    line.replace(/,\s*"/g, ',"'),
    { delimiter: hasTabs ? '\t' : ',' },
  ).data.flat().map((cell) => cell.trim())
  while (cells.at(-1) === '') cells.pop()
  return cells
}

/**
 * @param text has a person on each line: their address and their name, or the other way round
 * @returns those people
 */
export function peopleIn(text: string): Written[] {
  return text.split('\n').flatMap((written, i) => {
    const cells = cellsIn(written)
    if (cells.join('') === '') return []
    const [first, second = ''] = cells
    const [email, name] =
      !first.includes('@') && second.includes('@') ? [second, first] : [first, second]
    return [{
      line: i + 1, email: email.toLowerCase(), name, problem: cells.length > 2 ? TOO_MANY : null,
    }]
  })
}

/** @returns `text` without the lines with those numbers */
export const withoutLines = (text: string, lines: readonly number[]): string =>
  text.split('\n').filter((_, i) => !lines.includes(i + 1)).join('\n')

/**
 * @returns a table of people and their passwords, for a spreadsheet. A name that would be a
 *          formula there gets an apostrophe in front.
 */
export function tableOf(
  people: readonly (Person & { password: string })[],
  delimiter: ',' | '\t',
): string {
  return Papa.unparse(
    {
      fields: ['Name', 'Address', 'Password'],
      data: people.map(({ name, email, password }) => [name, email, password]),
    },
    { delimiter, escapeFormulae: true },
  )
}
