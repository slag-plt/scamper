# Shared by the scripts in this directory. Sourced, not run.
#
# Every one of these drives the compose stack in docker-compose.yml, because
# that is how the server runs in development and in production alike. The
# database is deliberately not published to the host (see the compose file), so
# reaching it means going through a container -- which is exactly the awkward
# step these scripts exist to hide.

set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

# Named explicitly so these work from any directory. Compose otherwise takes
# the project name from the working directory, and would invent a second,
# empty project when run from somewhere else.
#
# The override has to be listed too. Compose picks
# `docker-compose.override.yml` up on its own *only* when no `-f` is given, so
# naming the main file silently drops it -- and a script that ignores the
# override would recreate `web` without the bind mount someone deliberately
# added, undoing it with no message.
COMPOSE_FILES=(-f "${ROOT}/docker-compose.yml")
if [ -f "${ROOT}/docker-compose.override.yml" ]; then
  COMPOSE_FILES+=(-f "${ROOT}/docker-compose.override.yml")
fi

compose() {
  docker compose "${COMPOSE_FILES[@]}" "$@"
}

# Fails with something actionable rather than letting `exec` report a container
# name nobody has seen before.
require_server() {
  if [ -z "$(compose ps --status running --quiet server 2>/dev/null)" ]; then
    echo "The Scamper server is not running." >&2
    echo "Start it with: scripts/server/server-up" >&2
    exit 1
  fi
}

require_database() {
  if [ -z "$(compose ps --status running --quiet db 2>/dev/null)" ]; then
    echo "The database is not running." >&2
    echo "Start it with: scripts/server/server-up" >&2
    exit 1
  fi
}

# Starts the database alone if it is not running, and waits until it answers.
start_database() {
  if [ -z "$(compose ps --status running --quiet db 2>/dev/null)" ]; then
    compose up -d --no-build --wait db
  fi
}

# Runs a program in the database's container, as the database's root user.
#
# In the container because its port is deliberately unpublished. The password
# comes from the container's own environment, and goes through MYSQL_PWD so that
# it never appears in a process listing.
in_database() {
  compose exec -T db \
    sh -c 'MYSQL_PWD="${MARIADB_ROOT_PASSWORD}" exec "$@"' sh "$@"
}

# Prints what the database answers to a query, without headings.
ask_database() {
  in_database sh -c 'exec mariadb -u root -N -B -e "$1" "${MARIADB_DATABASE:-scamper}"' \
    sh "$1" < /dev/null
}

# Prints the column that says whose the rows of a table are: `user_id`, or `project_id`
# once it has been moved to projects (#903). Nothing if there is no such table yet. On
# the way there it has both, and the new one may still be empty.
#
# @param 1 files or histories, which are moved one after the other
owner_column() {
  ask_database "
    SELECT COLUMN_NAME FROM information_schema.COLUMNS
     WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = '$1'
       AND COLUMN_NAME IN ('user_id', 'project_id') AND IS_NULLABLE = 'NO'"
}

DUMPS="${ROOT}/dumps"

# Prints a dump, compressed or not.
read_dump() {
  gzip -cdf "$1"
}

# A dump that was cut short looks like any other until its last line, and
# restoring one leaves a database without most of its files.
is_complete_dump() {
  read_dump "$1" | tail -n 1 | grep -q '^-- Dump completed'
}

# Writes the whole database to a file, which only exists if the dump is complete.
#
# --single-transaction takes a consistent snapshot without locking anyone out,
# so this is safe to run against a server students are using.
#
# --hex-blob is not optional: files.contents is a LONGBLOB holding whatever a
# student uploaded (#385), and without it binary is written as escaped string
# literals that do not survive a restore.
#
# @param 1 the file; it is compressed if its name ends in .gz
dump_database() {
  local out="$1" pack=cat
  case "${out}" in *.gz) pack=gzip ;; esac

  mkdir -p "$(dirname "${out}")"
  if in_database sh -c 'exec mariadb-dump -u root --single-transaction --hex-blob \
       --max-allowed-packet=1G --databases "${MARIADB_DATABASE:-scamper}"' \
       < /dev/null | "${pack}" > "${out}.partial" \
     && is_complete_dump "${out}.partial"; then
    mv "${out}.partial" "${out}"
    echo "Wrote ${out} ($(wc -c < "${out}" | tr -d ' ') bytes)"
  else
    rm -f "${out}.partial"
    echo "The dump is not complete, so it was not kept." >&2
    return 1
  fi
}

# Deletes all but the newest dumps in a directory. Their names sort by time.
#
# @param 1 the directory
# @param 2 how many to keep
keep_newest_dumps() {
  find "$1" -maxdepth 1 -type f \
      \( -name 'scamper-*.sql' -o -name 'scamper-*.sql.gz' \) \
    | sort -r | tail -n "+$(($2 + 1))" | while read -r old; do rm -f "${old}"; done
}

# Takes the lock that keeps server-sync to one at a time, until this script ends.
# Anything else that must not meet a deployment takes it too. Where there is no
# `flock`, as on a Mac, there is no server-sync either.
#
# @param @ options for flock, such as -n not to wait
lock_deployments() {
  command -v flock > /dev/null || return 0
  exec 9> "${ROOT}/.sync.lock"
  flock "$@" 9
}

# While this file is there, a restore has begun and not ended, and the database
# holds a part of a dump. It says which dump puts back what was there before.
UNFINISHED_RESTORE="${ROOT}/.sync.restoring"

# Keeps the server from starting on such a database, where a student would find
# their files gone, or the migrations would make empty tables for the lost ones.
# It is not worth a dump either.
refuse_unfinished_restore() {
  if [ -f "${UNFINISHED_RESTORE}" ]; then
    echo "A restore did not finish. Until it does, the server stays stopped and" >&2
    echo "nothing is dumped. To put back what was there before:" >&2
    echo "  scripts/server/server-restore $(cat "${UNFINISHED_RESTORE}")" >&2
    exit 1
  fi
}

# Runs server/src/admin.ts inside the running server container.
#
# In the container because that is where the database is reachable from: it
# sits on compose's private network with no published port. `-T` keeps this
# usable in a pipe and from a script.
#
# stdin is closed on purpose. `exec` forwards it to the container, and admin.ts
# never reads it -- so without this, a command run before a prompt eats the
# answer that prompt was about to read, and user-delete's confirmation sees EOF.
admin() {
  require_server
  compose exec -T server node_modules/.bin/tsx server/src/admin.ts "$@" < /dev/null
}

# Asks before something irreversible. Answers other than the exact word are a
# no, so a stray return key cannot delete anyone's files.
confirm() {
  local prompt="$1" expected="$2" answer
  printf '%s\n' "${prompt}"
  printf 'Type %s to continue: ' "${expected}"
  read -r answer
  if [ "${answer}" != "${expected}" ]; then
    echo "Cancelled." >&2
    exit 1
  fi
}

# Prints usage and exits when a required argument is missing.
usage() {
  echo "Usage: $1" >&2
  exit 1
}

# Reads one setting from .env.
#
# The `|| true` is load-bearing. Under `set -euo pipefail` a grep that matches
# nothing fails its pipeline and aborts the whole script -- before any `${x:-…}`
# fallback can apply. That is not hypothetical: WEB_PORT is newer than most
# `.env` files, and without this a stack would come up and then the script would
# exit non-zero with nothing printed at all.
#
# @param 1 the variable's name
# @param 2 what to use when it is absent or empty
env_value() {
  local name="$1" fallback="$2" value
  # -f2- rather than -f2 so a value containing `=` survives intact.
  # The last one counts, as it does for compose.
  value="$(grep -E "^${name}=" "${ROOT}/.env" 2>/dev/null | tail -n 1 | cut -d= -f2- || true)"
  printf '%s' "${value:-${fallback}}"
}

# Prints the port that the site is on. The setting may have an address in front of it,
# as in 127.0.0.1:8080, which keeps other machines out.
web_port() {
  local setting
  setting="$(env_value WEB_PORT 8080)"
  printf '%s' "${setting##*:}"
}
