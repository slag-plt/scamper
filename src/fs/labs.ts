// Labs (#904). Only types, which is all that the server may import from here.

/** A lab, for those who run it: its owner, and the instructors that they added. */
export interface LabEntry {
  id: string
  name: string
  /** Its owner's name, for people to read. */
  owner: string
  /** Whether that is whoever asks. Only its owner may change a lab. */
  isOwner: boolean
  /**
   * The project whose files each student starts with: null if there is none, and 'gone' if
   * it was deleted. Either way they start with no files.
   */
  starter: { id: string; name: string } | 'gone' | null
  /** The secret part of its link, or null once that has ended. */
  link: string | null
  /** How many projects students have started from it. */
  groups: number
  /** When a student last edited one of those. */
  editedAt: string | null
}

/** One of those who run a lab. */
export interface Instructor {
  id: string
  name: string
}

/** Someone in a group. They chose the name, and an administrator the address. */
export interface Member {
  id: string
  name: string
  email: string
}

/** A project that was started from a lab, for those who run it. */
export interface Group {
  /** The project's. */
  id: string
  /** Its owner, and then those who may edit it by a link, the first of them first. */
  people: Member[]
  startedAt: string
  /** When one of them last changed something in it, or null if nobody has. */
  editedAt: string | null
  /** The file that they last edited, or null if there is none, or it is gone. */
  file: string | null
  /** The id of its document, if it has one. */
  doc: string | null
  /**
   * Where in it that was, as a Yjs relative position in JSON, which holds while the text
   * around it changes. Null if it is not known, as when all of the file was saved. It is not
   * found in `doc` if that has replaced the document that it is from.
   */
  place: string | null
}

/** What the link of a lab leads to, for whoever follows it. */
export interface LabInvitation {
  name: string
  /** The names of the instructors who will see what one starts, the lab's owner first. */
  instructors: string[]
  /** The project that they have started from it already. */
  started?: { id: string; name: string }
  /** One that a partner has started, and that they may edit. */
  joined?: { id: string; name: string }
}

/** What one of those who run a lab sees of it. */
export interface LabDetail {
  lab: LabEntry
  /**
   * The instructors that its owner added, the first of them first. One who is no instructor
   * any more stays among them without seeing the lab, until the owner removes them.
   */
  staff: Instructor[]
  /** What students have started from it, by the names of those who did. */
  groups: Group[]
  /** When the server says this, by its own clock, from which the times of the groups are. */
  now: string
}
