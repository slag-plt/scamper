import * as Y from 'yjs'
import { normalise, textIn } from './text'

/** @returns the text of a new document, holding `contents` */
export function newText(contents: string): Y.Text {
  const text = textIn(new Y.Doc())
  text.insert(0, normalise(contents))
  return text
}
