import type { Extension } from '@codemirror/state'
import { EditorView, ViewPlugin, type ViewUpdate } from '@codemirror/view'
import type { Awareness } from 'y-protocols/awareness'

import type { Presence } from '../../../live/person'
import { isFromElsewhere } from './binding'

/** How long a flag stays up once its cursor is still, in seconds. */
const REST_AFTER_S = 3

/**
 * Everyone else's cursor flies a flag with their name. It goes down once the cursor has
 * been still for a while, so as not to cover the code behind it, and up again when its
 * owner does something, or when one points at the cursor.
 */
const flagTheme = EditorView.theme({
  '.cm-ySelectionCaretDot': { display: 'none' },
  // Hidden too, or a screen reader would read the name in the middle of the code.
  '@keyframes cm-flag-rests': { to: { opacity: '0', visibility: 'hidden' } },
  '.cm-ySelectionInfo': {
    top: '-1.35em',
    padding: '0 0.35em',
    maxWidth: '20em',
    overflow: 'hidden',
    textOverflow: 'ellipsis',
    fontFamily: 'var(--font-sans)',
    fontSize: '0.7em',
    lineHeight: '1.4',
    borderRadius: '3px 3px 3px 0',
    opacity: '1',
    pointerEvents: 'none',
    animation: `cm-flag-rests 0.3s ${REST_AFTER_S.toString()}s forwards`,
  },
  '.cm-ySelectionCaret:hover > .cm-ySelectionInfo': { animation: 'none' },
  // There is no room above the first line.
  '.cm-line:first-child .cm-ySelectionInfo': {
    top: '1.6em',
    borderRadius: '0 3px 3px 3px',
  },
})

/** Raises flags as {@link flagTheme} says. Goes after `boundTo`, which draws the cursors. */
export function raiseFlags(awareness: Awareness): Extension {
  const plugin = ViewPlugin.define((view) => {
    let edits = 0

    function raise({ added, updated }: { added: number[]; updated: number[] }) {
      const states = awareness.getStates() as ReadonlyMap<number, Presence>
      const names = new Set(
        [...added, ...updated]
          .filter((client) => client !== awareness.clientID)
          .map((client) => states.get(client)?.user?.name),
      )
      for (const flag of view.dom.querySelectorAll('.cm-ySelectionInfo')) {
        if (!names.has(flag.textContent)) continue
        for (const animation of flag.getAnimations()) animation.currentTime = 0
      }
    }

    awareness.on('change', raise)
    return {
      // Typing has to be announced. Where a cursor is goes by the character after it,
      // so typing in front of that does not change it.
      update(update: ViewUpdate) {
        const isTyping = update.transactions.some((tr) => tr.docChanged && !isFromElsewhere(tr))
        if (isTyping) awareness.setLocalStateField('edits', ++edits)
      },
      destroy() {
        awareness.off('change', raise)
      },
    }
  })
  return [plugin, flagTheme]
}
