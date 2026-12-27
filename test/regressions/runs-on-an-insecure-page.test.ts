import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import { useExampleChecks } from '../../src/app/web/composables/use-example-checks'
import { useRepl } from '../../src/app/web/composables/use-repl'
import { transcriptText } from '../../src/app/web/repl-transcript'
import { localBackend, setBackend } from '../../src/fs'
import { LoggingChannel, mkLoc } from '../../src/lpm'
import Scamper, { initialize } from '../../src/scamper'
import { MockFileSystem } from '../stubs/mock-file-system'

// A browser has no `crypto.randomUUID` on a page at http://. Each run took its id from there,
// so nothing ran in the IDE on such a page, which one can use without saving (#915).

beforeEach(async () => {
  vi.stubGlobal('crypto', {})
  await initialize()
  const fs = new MockFileSystem()
  await fs.saveFile('helper.scm', '(define-export answer 42)')
  setBackend(localBackend(fs))
})

afterEach(() => { vi.unstubAllGlobals() })

const SRC = `(import "helper.scm")
;;; (double x) -> number?
;;;   x : number?
;;; Doubles.
;;; @example (double 2) -> 4
(define double (lambda (x) (* x 2)))
(double answer)`

test('a program runs, with a file that it imports', async () => {
  const out = new LoggingChannel()
  const run = await Scamper.getInstance().execute({ src: SRC, out, err: out })
  await run?.done
  expect(out.log).toEqual(['84'])
})

test('so do a trace, the examples and the REPL', async () => {
  const trace = await Scamper.getInstance().traceStatement({
    src: SRC,
    cursorLoc: mkLoc(7, 1, SRC.lastIndexOf('(double')),
    err: new LoggingChannel(),
  })
  expect(trace?.steps.length).toBeGreaterThan(0)

  const checks = useExampleChecks()
  await checks.runChecks(SRC, '')
  expect(checks.outcomes.value.map(({ status }) => status)).toEqual(['pass'])

  const repl = useRepl()
  await repl.open('a.scm', SRC)
  await repl.submit('(double 5)')
  expect(transcriptText(repl.entries.value)).toContain('10')
  repl.close()
})
