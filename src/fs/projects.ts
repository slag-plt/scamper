// A user's projects (#903). Only types, which is all that the server may import from
// here: `browser-projects.ts` and `server-projects.ts` say where the projects are.

import type { Backend } from './backend'

/** What someone may do with the files of a project. */
export type Access = 'edit' | 'view'

/**
 * What someone is in a project. Only its owner may share, rename and delete it. An
 * instructor runs the lab that it was started from (#904), and may do with its files what
 * those may who edit it.
 */
export type Role = 'owner' | 'edit' | 'instructor' | 'view'

/** A project, as one person sees it. */
export interface ProjectEntry {
  id: string
  name: string
  /** Its owner's name, for people to read. */
  owner: string
  role: Role
  /** The names of everyone else who has it, its owner first. */
  others: string[]
  /** Whether it is the one that everyone always has, which stays private. */
  isScratch: boolean
  /** Whether this person has put it out of the way. */
  isArchived: boolean
  /** When a file in it was last saved, or else when it was made. */
  changedAt: string
  /** The lab that it was started from, if it is in one (#904). */
  lab?: ProjectLab
}

/** A lab, as those see it who have a project of it. */
export interface ProjectLab {
  id: string
  name: string
  /** The names of the instructors who can see the project now, the lab's owner first. */
  instructors: string[]
  /** Whether students can still start. The project leaves the lab only after that. */
  hasLink: boolean
}

/** What the link to a project leads to, for whoever opens it. */
export interface ProjectInvitation {
  name: string
  /** Its owner's name. */
  owner: string
  /** What one may do with its files after joining. */
  access: Access
  /** Whether whoever asks owns the project, or has joined it and may do that already. */
  isTheirs: boolean
}

/** What someone has after joining a project by a link. */
export interface JoinedProject {
  id: string
  /**
   * The name of their own project of the same lab (#904). It was deleted, since nothing
   * had happened in it, and they work in this one now.
   */
  replaced?: string
  /** That project, if it stays since something has. */
  own?: { id: string; name: string }
}

/** Whom a project is shared with, for its owner. */
export interface Sharing {
  /** The secret part of each link there is. Whoever is signed in can follow it. */
  links: Partial<Record<Access, string>>
  /** Those who have joined by one, the first of them first. */
  members: Member[]
}

export interface Member {
  id: string
  name: string
  access: Access
}

/** Files of a project that are to go into another one. */
export interface ProjectFiles {
  /** The id of the project that has them. */
  project: string
  /** Is left out of their names, as is the slash after it. Empty for none. */
  folder: string
  /** Those to copy, by their full names. */
  names: string[]
  /** One to move, with its history. Only out of one's own Scratch, into a new project. */
  move?: string
}

/**
 * The projects of whoever uses this page, in the browser or on the server. Each of these
 * fails if there is no such project, or if it is not theirs to change.
 */
export interface Projects {
  /** @returns all of them, the last changed first */
  list(): Promise<ProjectEntry[]>

  /**
   * @returns the project `id`, or undefined if there is no such project. It can be one that
   *          is not in the list: a student's, for the instructors of its lab.
   */
  find(id: string): Promise<ProjectEntry | undefined>

  /**
   * Makes a project, with `files` in it if there are any. All of that or nothing.
   * @returns its id
   */
  create(name: string, files?: ProjectFiles): Promise<string>

  /** Copies files into the project `id`: all of them, or none if a name is taken there. */
  copyFiles(id: string, files: Omit<ProjectFiles, 'move'>): Promise<void>

  rename(id: string, name: string): Promise<void>

  /** Puts a project out of the way in the list, or back. */
  setArchived(id: string, isArchived: boolean): Promise<void>

  /** Deletes a project for good, with its files and histories. */
  remove(id: string): Promise<void>

  /** @returns the files of the project `id`, or undefined if there is no such project */
  open(id: string): Promise<Backend | undefined>

  /** @returns the files of the project that everyone always has */
  openScratch(): Promise<Backend>
}
