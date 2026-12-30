-- The MariaDB schema behind the server's storage, of this version:
--
-- Version 3
--
-- Raise it with every change to a table that is here already, and say in
-- server/src/migrations.ts how an older database gets there. A new table needs neither.
--
-- Applied by server/src/db.ts on every start, after that. Every statement is
-- `IF NOT EXISTS`, so applying it twice does nothing the second time, and does
-- nothing either to a table that has changed here since it was made.
--
-- BetterAuth owns the authentication tables (user, session, account,
-- verification) and its CLI creates them -- `npm run db:migrate --workspace
-- @scamper/server`. The tables below reference `user`, so that has to have run
-- first; db.ts says so if it hasn't.

-- What files are in (#903). Constraints have names of their own in the whole database,
-- so never use one for a second table.
CREATE TABLE IF NOT EXISTS projects (
  -- Random, and never used again. Compared to the letter, unlike the ids of accounts.
  id         CHAR(36) COLLATE utf8mb4_nopad_bin PRIMARY KEY,
  owner_id   VARCHAR(36)  NOT NULL,
  -- For people to read. Two projects may have the same.
  name       VARCHAR(255) NOT NULL,
  -- The owner again, if this is the Scratch project that every account has, or NULL.
  -- Unique, so that nobody has two.
  scratch_of VARCHAR(36)  NULL,
  created_at DATETIME(3)  NOT NULL,

  UNIQUE KEY uniq_scratch (scratch_of),
  KEY idx_owner (owner_id),
  CONSTRAINT chk_scratch CHECK (scratch_of IS NULL OR scratch_of = owner_id),
  -- Not CASCADE: whoever deletes an account has to say first what becomes of its
  -- projects. See `deleteAccount`.
  CONSTRAINT fk_project_owner FOREIGN KEY (owner_id) REFERENCES user (id)
    ON DELETE RESTRICT
);

-- That someone has put a project out of the way, in their own list only.
CREATE TABLE IF NOT EXISTS archived_projects (
  user_id    VARCHAR(36) NOT NULL,
  project_id CHAR(36) COLLATE utf8mb4_nopad_bin NOT NULL,

  PRIMARY KEY (user_id, project_id),
  CONSTRAINT fk_archived_project FOREIGN KEY (project_id) REFERENCES projects (id)
    ON DELETE CASCADE,
  CONSTRAINT fk_archived_user FOREIGN KEY (user_id) REFERENCES user (id)
    ON DELETE CASCADE
);

-- The links that let others into a project, at most one of each kind.
CREATE TABLE IF NOT EXISTS project_links (
  project_id CHAR(36) COLLATE utf8mb4_nopad_bin NOT NULL,
  access     ENUM('edit', 'view') NOT NULL,
  -- Random, and all that it takes to follow the link. Compared to the letter.
  token      CHAR(22) COLLATE utf8mb4_nopad_bin NOT NULL,

  PRIMARY KEY (project_id, access),
  UNIQUE KEY uniq_token (token),
  CONSTRAINT fk_project_link FOREIGN KEY (project_id) REFERENCES projects (id)
    ON DELETE CASCADE
);

-- Who has followed one, and so has the project until its owner or they end that. Never
-- its owner.
CREATE TABLE IF NOT EXISTS project_members (
  project_id CHAR(36) COLLATE utf8mb4_nopad_bin NOT NULL,
  user_id    VARCHAR(36)          NOT NULL,
  access     ENUM('edit', 'view') NOT NULL,
  joined_at  DATETIME(3)          NOT NULL,

  PRIMARY KEY (project_id, user_id),
  CONSTRAINT fk_project_member FOREIGN KEY (project_id) REFERENCES projects (id)
    ON DELETE CASCADE,
  CONSTRAINT fk_project_member_user FOREIGN KEY (user_id) REFERENCES user (id)
    ON DELETE CASCADE
);

-- The files of a project. One row per file, replaced in place on save. They belonged to
-- an account at first, and migrate-projects.ts moves them.
CREATE TABLE IF NOT EXISTS files (
  id         BIGINT UNSIGNED AUTO_INCREMENT PRIMARY KEY,
  project_id CHAR(36) COLLATE utf8mb4_nopad_bin NOT NULL,
  -- Binary collation, because these are filenames. MariaDB's default is
  -- case- and accent-insensitive, which would make Homework.scm and
  -- homework.scm one row -- silently keeping one file's contents under the
  -- other's name -- and neither OPFS nor the Node backend behaves that way.
  name       VARCHAR(255) COLLATE utf8mb4_bin NOT NULL,
  -- Bytes, not text: files include images and other things that are not
  -- UTF-8, and a text column would reject or mangle them (#385). Text
  -- files are simply their UTF-8 bytes.
  contents   LONGBLOB     NOT NULL,
  updated_at DATETIME(3)  NOT NULL,
  -- MariaDB works these out as it writes the contents. A list has the beginning of each
  -- file, and an account can store only so much, neither of which is worth reading them (#988).
  preview    VARBINARY(1000) AS (LEFT(contents, 1000)) STORED,
  size       INT UNSIGNED    AS (OCTET_LENGTH(contents)) STORED,

  -- Every file operation is scoped to one project and one name, which is exactly
  -- the FS interface: load, save, delete, rename, and exists all key on it.
  UNIQUE KEY uniq_project_name (project_id, name),
  KEY idx_file_size (project_id, size),
  CONSTRAINT fk_file_project FOREIGN KEY (project_id) REFERENCES projects (id)
    ON DELETE CASCADE
);

-- The document that a file is edited through while pages have it open (#902), made
-- when the first one does. `files.contents` always holds the same text, so all of
-- this can be deleted while nobody has a file open: it is made again.
CREATE TABLE IF NOT EXISTS documents (
  file_id   BIGINT UNSIGNED PRIMARY KEY,
  -- Random, and never used again. A page that still holds the edits of an older
  -- document would double the text of a newer one if it could not tell them apart.
  -- Compared to the letter, as the server does, and it would take an id with other
  -- capitals or a space after it for a second document of the same file.
  doc_id    CHAR(36)    COLLATE utf8mb4_nopad_bin NOT NULL,
  -- What Yjs needs to merge edits: the text, and where each piece came from.
  state     LONGBLOB    NOT NULL,
  -- The same instant as `files.updated_at`, unless something else has written the
  -- file since.
  stored_at DATETIME(3) NOT NULL,
  -- As in `files`.
  size      INT UNSIGNED AS (OCTET_LENGTH(state)) STORED,

  UNIQUE KEY uniq_doc (doc_id),
  -- Or adding the sizes up would read every small `state`, which is kept beside them.
  KEY idx_doc_size (file_id, size),
  CONSTRAINT fk_doc_file FOREIGN KEY (file_id) REFERENCES files (id)
    ON DELETE CASCADE
);

-- A file's save history, kept separate from `files` on purpose: a history
-- outlives the file it belongs to, so a student can recover an accidental
-- delete (#42). `deleted_at` is that tombstone, not a row-deletion marker.
CREATE TABLE IF NOT EXISTS histories (
  id         BIGINT UNSIGNED AUTO_INCREMENT PRIMARY KEY,
  project_id CHAR(36) COLLATE utf8mb4_nopad_bin NOT NULL,
  filename   VARCHAR(255) COLLATE utf8mb4_bin NOT NULL,
  deleted_at DATETIME(3)  NULL,

  UNIQUE KEY uniq_project_file (project_id, filename),
  CONSTRAINT fk_hist_project FOREIGN KEY (project_id) REFERENCES projects (id)
    ON DELETE CASCADE
);

-- One row per recorded version, rather than one blob per file.
--
-- This is the point of the whole arrangement. As a flat file, listing which
-- files have a history meant reading every snapshot of every file, and adding
-- one meant rewriting all the others. As rows:
--
--   list    SELECT filename, deleted_at FROM histories WHERE project_id = ?
--   index   SELECT id, taken_at FROM snapshots WHERE history_id = ?
--             ORDER BY taken_at DESC, id DESC
--   read    SELECT contents FROM snapshots WHERE id = ? AND history_id = ?
--   has     SELECT 1 FROM snapshots WHERE history_id = ? AND checksum = ?
--   record  trim to one less than MAX_SNAPSHOTS_ON_SERVER, then INSERT
--
-- Only `read` touches `contents`, that of the one version being shown.
CREATE TABLE IF NOT EXISTS snapshots (
  id         BIGINT UNSIGNED AUTO_INCREMENT PRIMARY KEY,
  history_id BIGINT UNSIGNED NOT NULL,
  taken_at   DATETIME(3)     NOT NULL,
  -- Text, unlike `files.contents` above, and deliberately so: history is only
  -- ever recorded from the editor buffer, and a binary file never loads into
  -- the editor, so a blob cannot reach this table. Keeping it TEXT documents
  -- that, has MariaDB validate UTF-8 on insert, and leaves FULLTEXT indexing
  -- available if searching a history is ever wanted.
  contents   LONGTEXT        NOT NULL,
  -- As in `files`. To find a version by what is in it, without hashing all of them (#984).
  checksum   BINARY(32)      AS (UNHEX(SHA2(contents, 256))) STORED,
  size       INT UNSIGNED    AS (OCTET_LENGTH(contents)) STORED,

  CONSTRAINT fk_snap_hist FOREIGN KEY (history_id) REFERENCES histories (id)
    ON DELETE CASCADE,
  -- Newest-first is the only order anything asks for. `id` breaks ties, since
  -- two forced saves can land in the same millisecond.
  KEY idx_hist_time (history_id, taken_at DESC, id DESC),
  -- With the size, to add those up from this alone.
  KEY idx_hist_checksum (history_id, checksum, size)
);

-- Who edited the file since the version before (#903). None for versions from before this
-- table, nor for whoever's account is deleted.
CREATE TABLE IF NOT EXISTS snapshot_authors (
  snapshot_id BIGINT UNSIGNED NOT NULL,
  user_id     VARCHAR(36)     NOT NULL,

  PRIMARY KEY (snapshot_id, user_id),
  CONSTRAINT fk_author_snapshot FOREIGN KEY (snapshot_id) REFERENCES snapshots (id)
    ON DELETE CASCADE,
  CONSTRAINT fk_author_user FOREIGN KEY (user_id) REFERENCES user (id)
    ON DELETE CASCADE
);

-- Who may run labs (#904), which only the administrator says: scripts/server/user-instructor.
CREATE TABLE IF NOT EXISTS instructors (
  user_id VARCHAR(36) PRIMARY KEY,
  CONSTRAINT fk_instructor_user FOREIGN KEY (user_id) REFERENCES user (id)
    ON DELETE CASCADE
);

-- A lab: a link for students, and the project whose files each of them starts with. It
-- goes with its owner's account.
CREATE TABLE IF NOT EXISTS labs (
  -- Random, but no secret: the link has one of its own.
  id          CHAR(36) COLLATE utf8mb4_nopad_bin PRIMARY KEY,
  owner_id    VARCHAR(36)  NOT NULL,
  name        VARCHAR(255) NOT NULL,
  -- Whether students start with files, and the project that has them. That is NULL once
  -- the project is deleted.
  has_starter BOOLEAN      NOT NULL,
  starter_id  CHAR(36) COLLATE utf8mb4_nopad_bin NULL,
  -- As in project_links. NULL once the link has ended.
  token       CHAR(22) COLLATE utf8mb4_nopad_bin NULL,
  created_at  DATETIME(3)  NOT NULL,

  UNIQUE KEY uniq_lab_token (token),
  KEY idx_lab_owner (owner_id),
  CONSTRAINT fk_lab_owner FOREIGN KEY (owner_id) REFERENCES user (id)
    ON DELETE CASCADE,
  CONSTRAINT fk_lab_starter FOREIGN KEY (starter_id) REFERENCES projects (id)
    ON DELETE SET NULL
);

-- The other instructors of a lab, such as teaching assistants. Never its owner.
CREATE TABLE IF NOT EXISTS lab_staff (
  lab_id    CHAR(36) COLLATE utf8mb4_nopad_bin NOT NULL,
  user_id   VARCHAR(36) NOT NULL,
  joined_at DATETIME(3) NOT NULL,

  PRIMARY KEY (lab_id, user_id),
  CONSTRAINT fk_lab_staff_lab FOREIGN KEY (lab_id) REFERENCES labs (id)
    ON DELETE CASCADE,
  CONSTRAINT fk_lab_staff_user FOREIGN KEY (user_id) REFERENCES user (id)
    ON DELETE CASCADE
);

-- The projects that students started from a lab, each from one at most. Such a row is all
-- that ties a project to a lab. Without it the project is like any other.
CREATE TABLE IF NOT EXISTS lab_projects (
  project_id   CHAR(36) COLLATE utf8mb4_nopad_bin PRIMARY KEY,
  lab_id       CHAR(36) COLLATE utf8mb4_nopad_bin NOT NULL,
  -- NULL once that account is gone, and the project is a partner's.
  started_by   VARCHAR(36) NULL,
  started_at   DATETIME(3) NOT NULL,
  -- The last edit of a student, or NULL: when, in which of `files`, and where in it, as a
  -- Yjs relative position in JSON. The file may be gone by now.
  edited_at    DATETIME(3) NULL,
  edited_file  BIGINT UNSIGNED NULL,
  edited_place VARCHAR(255) NULL,

  -- One project for each student, however often they press Start.
  UNIQUE KEY uniq_lab_start (lab_id, started_by),
  CONSTRAINT fk_lab_project FOREIGN KEY (project_id) REFERENCES projects (id)
    ON DELETE CASCADE,
  CONSTRAINT fk_lab_project_lab FOREIGN KEY (lab_id) REFERENCES labs (id)
    ON DELETE CASCADE,
  CONSTRAINT fk_lab_project_started_by FOREIGN KEY (started_by) REFERENCES user (id)
    ON DELETE SET NULL
);

-- Who may administer this server (#920), which only scripts/server/user-admin says.
CREATE TABLE IF NOT EXISTS administrators (
  user_id VARCHAR(36) PRIMARY KEY,
  CONSTRAINT fk_administrator_user FOREIGN KEY (user_id) REFERENCES user (id)
    ON DELETE CASCADE
);

-- What people did (#920), for administrators, and for a year: see event-log.ts. Never what
-- is in a file, nor a link, which is all that it takes to get in. When an account is deleted,
-- its entries stay, without `name` and `detail` where those are a name or an address of it.
CREATE TABLE IF NOT EXISTS events (
  id         BIGINT UNSIGNED AUTO_INCREMENT PRIMARY KEY,
  at         DATETIME(3)  NOT NULL,
  -- One of the `EventKind`s in src/fs/admin.ts.
  kind       VARCHAR(40)  NOT NULL,
  -- Who did it, and whom it is about, which each kind has always or never. NULL once that
  -- account is gone. Nobody can tell who did it if a sign-in failed.
  actor_id   VARCHAR(36)  NULL,
  subject_id VARCHAR(36)  NULL,
  -- Whether nobody did it who is signed in, but one of the scripts in scripts/server.
  by_script  BOOLEAN      NOT NULL DEFAULT FALSE,
  -- What the project, the lab or the person was called from that moment on, or the address
  -- of an account that was deleted.
  name       VARCHAR(255) NULL,
  -- What else there is to say, such as what that was called before, or whether someone joined
  -- a project to edit or to view.
  detail     VARCHAR(255) NULL,

  -- For the page with the log, which lists the newest first.
  KEY idx_event_time (at),
  -- For the newest sign-in of each account, and what one person did. The key below makes an
  -- index for what is about them.
  KEY idx_event_actor (actor_id, kind, at),
  CONSTRAINT fk_event_actor FOREIGN KEY (actor_id) REFERENCES user (id)
    ON DELETE SET NULL,
  CONSTRAINT fk_event_subject FOREIGN KEY (subject_id) REFERENCES user (id)
    ON DELETE SET NULL
);

-- The notice for everyone (#920): see notices.ts.
CREATE TABLE IF NOT EXISTS notice (
  -- Always 1, so there is one row at most.
  id      TINYINT      PRIMARY KEY CHECK (id = 1),
  text    VARCHAR(255) NOT NULL,
  set_at  DATETIME(3)  NOT NULL,
  -- When it ends by itself, or NULL if it does not.
  ends_at DATETIME(3)  NULL
);

-- Retention (src/history/policy.ts MAX_SNAPSHOTS_ON_SERVER) is enforced before each
-- insert rather than by a trigger, so the limit lives beside that of the browser:
--
--   SELECT id FROM snapshots WHERE history_id = ?
--    ORDER BY taken_at DESC, id DESC OFFSET ? ROWS;
--   DELETE FROM snapshots WHERE id IN (...);
