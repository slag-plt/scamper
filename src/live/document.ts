import * as Y from 'yjs'
import { normalise } from './text'

/** @returns the text of a new document, holding `contents` */
export function newText(contents: string): Y.Text {
  const text = new Y.Doc().getText('contents')
  text.insert(0, normalise(contents))
  return text
}
