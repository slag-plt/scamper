// What the server writes to its log (#1002). Whoever reads that, or is sent a part of it for
// help, may not be someone who may read what students write.

import { inspect } from 'node:util'

/** Characters that could pass for another entry, or change what a terminal shows. */
const CONTROLS = /[\p{Cc}\p{Zl}\p{Zp}\p{Bidi_Control}]/gu

/** How many errors to follow of those that caused each other, which could be a circle. */
const MAX_CAUSES = 5

/**
 * @returns what the log has of `error`: where it comes from, and its message. Not all that
 *          it has: that of a failed query has the query, with every value in it, such as the
 *          text of a file or the hash of a password.
 */
function aboutError(error: Error, causes = MAX_CAUSES): string {
  const { message, stack = '', cause } = error
  const { code, errno } = error as { code?: string | number | null; errno?: number }
  const about = [
    // The message can be from after the stack was written, as for a failed query.
    stack.includes(message) ? stack : `${message}\n${stack}`,
    // The number too, since mysql2 knows those of MySQL, and calls some of MariaDB's wrong.
    ...(code == null ? [] : [`code: ${code.toString()} (${errno?.toString() ?? '-'})`]),
  ]
  const others = [cause, ...(error instanceof AggregateError ? error.errors as unknown[] : [])]
  if (causes > 0) {
    for (const other of others) {
      if (other instanceof Error) about.push(`because of ${aboutError(other, causes - 1)}`)
    }
  }
  return about.join('\n')
}

/** @returns `value` as the log has it, in which only the first line begins at the margin */
export function forLog(value: unknown): string {
  const text = value instanceof Error
    ? aboutError(value)
    : typeof value === 'string' ? value : inspect(value, { depth: 0 })
  return text.replace(CONTROLS, (control) =>
    control === '\n' ? '\n    ' : `\\u${control.charCodeAt(0).toString(16).padStart(4, '0')}`)
}

/**
 * Has `log` leave out of errors and warnings what is nobody's business. It is done here and
 * not where each is written, since the libraries write some too.
 */
export function keepClean(log: Pick<Console, 'error' | 'warn'>): void {
  for (const level of ['error', 'warn'] as const) {
    const write = log[level].bind(log)
    log[level] = (...values: unknown[]) => { write('%s', values.map(forLog).join(' ')) }
  }
}
