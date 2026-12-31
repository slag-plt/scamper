// Says what is wrong with a form that has the wrong parts. The parse tree does not
// tell, since error recovery stops at the first part that does not fit, so the parts
// are counted here from the tokens of the source.
import { statementKeywords, tokenParser } from './repair.js'

/** A token, or a form: what is in a pair of brackets, whose `name` is the opening one. */
export interface Part {
  name: string
  parts: Part[]
}

/** The `name` of text that is no token at all. */
const NO_TOKEN = '⚠'

/** @returns the forms in `text`, whose brackets are balanced, by where they start */
export function readForms(text: string): Map<number, Part> {
  const forms = new Map<number, Part>()
  const open: Part[] = []
  for (let t = tokenParser.parse(text).topNode.firstChild; t !== null; t = t.nextSibling) {
    if (t.name === 'Close') {
      open.pop()
    } else if (t.name !== 'LineComment' && t.name !== 'AnonHash') {
      const isForm = t.name === 'Open'
      const part = { name: isForm ? text[t.from] : t.type.isError ? NO_TOKEN : t.name, parts: [] }
      open.at(-1)?.parts.push(part)
      if (isForm) {
        open.push(part)
        forms.set(t.from, part)
      }
    }
  }
  return forms
}

/** @returns `keyword` as a noun, such as "An if" */
const named = (keyword: string) => `${/^[aeiou]/.test(keyword) ? 'An' : 'A'} ${keyword}`

/** @returns `items` as a list in a sentence, such as "a guard, an if-branch and an else-branch" */
const listed = (items: string[]) =>
  items.length < 2 ? items.join('') : `${items.slice(0, -1).join(', ')} and ${items[items.length - 1]}`

/**
 * @param needed what the form needs, in order, each with its article
 * @param several what to call too many of them
 * @returns which of them it does not have, or that it has too many, or undefined if neither
 */
function miscounted(
  keyword: string,
  parts: Part[],
  needed: string[],
  several: (count: number) => string,
): string | undefined {
  if (parts.length === needed.length) return undefined
  const without = needed.slice(parts.length).map((n) => n.replace(/^an? /, 'no '))
  const problem =
    parts.length === 0 ? 'is empty'
    : parts.length < needed.length ? `has ${listed(without)}`
    : `has ${several(parts.length)}`
  return `${named(keyword)} needs ${listed(needed)}, but this one ${problem}.`
}

const isStatement = ({ parts }: Part) =>
  parts.length > 0 && statementKeywords.includes(parts[0].name)

/** What is wrong with the count of a form that ends in a body, after one other part. */
function miscountedBody(keyword: string, parts: Part[], first: string): string | undefined {
  const message = miscounted(keyword, parts, [first, 'a body'], (n) => `${String(n - 1)} bodies`)
  // A begin takes no statements.
  const fitsBegin = parts.length > 2 && !parts.slice(1).some(isStatement)
  return message && (fitsBegin ? `${message} Put them in a begin.` : message)
}

const isPair = ({ name, parts }: Part) => name === '[' && parts.length === 2

/** What is wrong with the branches of a cond or match. */
function badBranches(keyword: string, branches: Part[], first: string): string | undefined {
  const example = `as in [${first} value]`
  return branches.every(isPair) ? undefined
    : branches.every((b) => b.name === '[')
      ? `A branch of a ${keyword} needs a ${first} and a value, ${example}.`
      : `The branches of a ${keyword} go in brackets, ${example}.`
}

function badLet(keyword: string, parts: Part[]): string | undefined {
  // A let with a name, as other Schemes have it.
  if (parts[0]?.name === 'Identifier' && parts[1]?.name === '(') return undefined
  if (parts.length > 0) {
    const [{ name, parts: bindings }] = parts
    const example = 'as in (let ([x 1]) ...)'
    if (name !== '(' || bindings.some((b) => b.name !== '[')) {
      return `The bindings of a let go in brackets, ${example}.`
    }
    if (!bindings.every(isPair)) return `A binding of a let needs a name and a value, ${example}.`
  }
  return miscountedBody(keyword, parts, 'a list of bindings')
}

function badDefine(keyword: string, parts: Part[]): string | undefined {
  if (parts.length > 0 && parts[0].name === '(') {
    return `${named(keyword)} needs a name first. To define a function, write (${keyword} f (lambda (x) ...)).`
  }
  if (parts.length > 0 && parts[0].name !== 'Identifier') return undefined
  return miscounted(keyword, parts, ['a name', 'a value'], (n) => `${String(n - 1)} values`)
}

/** What is wrong with the parts of each form, after its keyword. */
const problems: Partial<Record<string, (parts: Part[], keyword: string) => string | undefined>> = {
  if: (parts, keyword) =>
    miscounted(keyword, parts, ['a guard', 'an if-branch', 'an else-branch'], (n) => `${String(n)} parts`),
  define: (parts, keyword) => badDefine(keyword, parts),
  'define-export': (parts, keyword) => badDefine(keyword, parts),
  lambda: (parts, keyword) =>
    parts.length > 0 && parts[0].name !== '('
      ? 'The parameters of a lambda go in parentheses, as in (lambda (x) ...).'
      : miscountedBody(keyword, parts, 'a list of parameters'),
  let: (parts, keyword) => badLet(keyword, parts),
  cond: (parts, keyword) => badBranches(keyword, parts, 'test'),
  match: (parts, keyword) =>
    parts.length === 0
      ? 'A match needs a value and a list of branches, but this one is empty.'
      : badBranches(keyword, parts.slice(1), 'pattern'),
  begin: (parts) =>
    parts.length === 0 ? 'A begin needs at least one expression, but this one is empty.' : undefined,
  display: (parts, keyword) =>
    miscounted(keyword, parts, ['a value'], (n) => `${String(n)} values`),
  import: () =>
    'An import needs one library or one file, as in (import image) or (import "shapes.scm").',
  struct: () => 'A struct needs a name and a list of fields, as in (struct point (x y)).',
}

/**
 * @param form one that does not parse
 * @param isCall whether it was taken for a function application
 * @returns what is wrong with it, or undefined if that is not certain
 */
export function whatIsWrong(form: Part, isCall: boolean): string | undefined {
  if (form.parts.length === 0 || form.parts.some((p) => p.name === NO_TOKEN)) return undefined
  const [{ name: keyword }, ...parts] = form.parts
  if (!isCall) return problems[keyword]?.(parts, keyword)
  if (!isStatement(form)) return undefined
  const advice = keyword === 'define' ? ' Use a let there, as in (let ([x 1]) ...).' : ''
  return `${named(keyword)} can't be inside another form.${advice}`
}
