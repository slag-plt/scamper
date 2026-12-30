# Shared by the scripts in this directory. Sourced, not run.
#
# Every one of these drives the compose stack in docker-compose.yml, because
# that is how the server runs in development and in production alike. The
# database is deliberately not published to the host (see the compose file), so
# reaching it means going through a container -- which is exactly the awkward
# step these scripts exist to hide.

set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

# Which stack these scripts are about. It is the one with the settings in `.env`, or with
# SCAMPER_STACK=test the one that `test-server` starts. What is a stack's own is in a
# folder: its .env, its dumps, and what these scripts note about it.
case "${SCAMPER_STACK:-}" in
  '')
    STACK="${ROOT}"
    START=scripts/server/server-up ;;
  test)
    STACK="${ROOT}/.test-server"
    START=scripts/server/test-server
    # Compose would take these from the shell before it looks into the .env, and with them
    # the images or the ports of another stack.
    unset SCAMPER_TAG SCAMPER_TRUSTED_ORIGINS WEB_PORT SERVER_PORT TEST_ADDRESS TEST_NAME \
      BETTER_AUTH_URL BETTER_AUTH_SECRET MARIADB_DATABASE MARIADB_USER MARIADB_PASSWORD \
      MARIADB_ROOT_PASSWORD COMPOSE_PROFILES SCAMPER_TRUSTED_PROXIES ;;
  *)
    echo "SCAMPER_STACK can only be \"test\", and not \"${SCAMPER_STACK}\"." >&2
    exit 1 ;;
esac

# Named explicitly so these work from any directory. Compose otherwise takes
# the project name from the working directory, and would invent a second,
# empty project when run from somewhere else.
#
# The override has to be listed too. Compose picks
# `docker-compose.override.yml` up on its own *only* when no `-f` is given, so
# naming the main file silently drops it -- and a script that ignores the
# override would recreate `web` without the bind mount someone deliberately
# added, undoing it with no message.
OVERRIDE="${STACK}/docker-compose.override.yml"
COMPOSE_OPTIONS=(-f "${ROOT}/docker-compose.yml")
if [ "${STACK}" != "${ROOT}" ]; then
  COMPOSE_OPTIONS+=(-f "${ROOT}/docker-compose.test.yml"
    --project-name scamper-test --env-file "${STACK}/.env")
elif [ -f "${OVERRIDE}" ]; then
  COMPOSE_OPTIONS+=(-f "${OVERRIDE}")
fi

compose() {
  docker compose "${COMPOSE_OPTIONS[@]}" "$@"
}

# Fails with something actionable rather than letting `exec` report a container
# name nobody has seen before.
require_server() {
  if [ -z "$(compose ps --status running --quiet server 2>/dev/null)" ]; then
    echo "The Scamper server is not running." >&2
    echo "Start it with: ${START}" >&2
    exit 1
  fi
}

require_database() {
  if [ -z "$(compose ps --status running --quiet db 2>/dev/null)" ]; then
    echo "The database is not running." >&2
    echo "Start it with: ${START}" >&2
    exit 1
  fi
}

# Starts the database alone if it is not running, and waits until it answers, which it
# does not either for a while after a crash.
start_database() {
  compose --progress quiet up -d --no-build --no-recreate --wait db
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

# Prints the version of the tables in the text of a schema.sql. Those from before there
# were versions are 1.
version_in() {
  local version
  version="$(sed -n '/^-- Version [0-9][0-9]*$/ { s/^-- Version //p; q; }' <<< "$1")"
  echo "${version:-1}"
}

# Prints the version of the database's tables, which it can be half way to. It is 0 if
# they have not all been made, so that there is nothing in them to keep.
#
# Fails if the database does not answer. Bash goes on after that, unless the caller
# assigns this to a variable first.
database_version() {
  local tables
  tables="$(ask_database 'SHOW TABLES')" || return
  if ! grep -qx snapshots <<< "${tables}"; then
    echo 0
  elif ! grep -qx schema_versions <<< "${tables}"; then
    echo 1
  else
    ask_database 'SELECT COALESCE(MAX(version), 1) FROM schema_versions'
  fi
}

DUMPS="${STACK}/dumps"

# Prints a dump, compressed or not.
read_dump() {
  gzip -cdf "$1"
}

# A dump that was cut short looks like any other until its last line, and
# restoring one leaves a database without most of its files.
is_complete_dump() {
  read_dump "$1" | tail -n 1 | grep -q '^-- Dump completed'
}

# Writes the whole database to a file, which only exists if the dump is complete. It is
# safe to run while students use the server. How it is written is in dump-options.txt, by
# which the administrators' page goes too.
#
# Only whoever runs this can read it, or enter the folder with all of them, since it has
# everyone's files and password hashes (#1011).
#
# @param 1 the file; it is compressed if its name ends in .gz
dump_database() {
  local out="$1" pack=cat options
  case "${out}" in *.gz) pack=gzip ;; esac
  options="$(grep '^--' "${ROOT}/server/dump-options.txt")"

  mkdir -p "$(dirname "${out}")"
  if [ -d "${DUMPS}" ] && ! chmod go= "${DUMPS}"; then
    echo "Others may be able to read what is in ${DUMPS}." >&2
  fi
  rm -f "${out}.partial"
  (umask 077 && : > "${out}.partial")
  # Not in quotes, since each option is an argument of its own.
  if in_database sh -c 'exec mariadb-dump -u root "$@" --databases "${MARIADB_DATABASE:-scamper}"' \
       sh ${options} < /dev/null | "${pack}" > "${out}.partial" \
     && is_complete_dump "${out}.partial"; then
    mv "${out}.partial" "${out}"
    echo "Wrote ${out} ($(wc -c < "${out}" | tr -d ' ') bytes)"
  else
    rm -f "${out}.partial"
    echo "The dump is not complete, so it was not kept." >&2
    return 1
  fi
}

# Has the log say that there is a new dump, for the administrators' page (#920). The dump
# stands without that: a database from before there was a log has no such table.
note_dump() {
  ask_database "INSERT INTO events (at, kind, by_script)
                VALUES (UTC_TIMESTAMP(3), 'database-dumped', TRUE)" \
    || echo "The log could not take a note of this dump, which is as good without." >&2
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
# A script that one of them runs inherits the open file, and the lock with it. Opening
# the file once more would have it wait for the script that is waiting for it.
#
# @param @ options for flock, such as -n not to wait
lock_deployments() {
  command -v flock > /dev/null || return 0
  local lock="${STACK}/.sync.lock"
  # There is one test server for all checkouts.
  if [ "${STACK}" != "${ROOT}" ]; then lock="/tmp/scamper-test-${UID}.lock"; fi
  if ! [ /dev/fd/9 -ef "${lock}" ]; then
    exec 9> "${lock}"
  fi
  flock "$@" 9
}

# Waits for its turn, and says so.
wait_for_deployments() {
  lock_deployments -n && return
  echo "Waiting for a deployment to finish..."
  lock_deployments
}

# While this file is there, a restore has begun and not ended, and the database
# holds a part of a dump. It says which dump puts back what was there before.
UNFINISHED_RESTORE="${STACK}/.sync.restoring"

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

# While this file is there, the database is on its way to a newer version, and the server
# is stopped. Its lines are:
#
#   1. the dump that holds what was there before, with the checksums beside it
#   2. the version of the database before
#   3. the id of the server's container, or nothing if none was running
UNFINISHED_UPGRADE="${STACK}/.sync.upgrading"

# What the containers that run a migration are labelled with.
MIGRATION_LABEL="scamper.migration=${STACK}"

# Makes sure that no migration is running. One goes on without the script that began it.
# Without its program, the database still ends the statement that it is at, and has the
# migration's lock until then.
#
# This and the next one also run as `db-migrate` ends early. There, before bash 5.3, a
# `return` without a number gives the status that the script was ending with, which stops
# it once more.
end_migrations() {
  docker ps --quiet --filter "label=${MIGRATION_LABEL}" | while read -r container; do
    docker rm --force "${container}" > /dev/null || true
  done
  local lock="SELECT GET_LOCK(CONCAT('scamper-migration ', DATABASE()), "
  if [ "$(ask_database "${lock} 0)")" = 1 ]; then return 0; fi
  echo "Waiting for the database to end a migration that was cut off..." >&2 || true
  if [ "$(ask_database "${lock} 7200)")" != 1 ]; then
    echo "It has not in two hours." >&2
    exit 1
  fi
}

# Ends an upgrade that was cut off early, while the database was still of the version
# before: the old server goes on. Otherwise that server could not read it any more, so
# the file above stays.
undo_early_upgrade() {
  if [ ! -f "${UNFINISHED_UPGRADE}" ]; then return 0; fi
  start_database
  end_migrations
  local before old server now
  { read -r before; read -r old; read -r server; } < "${UNFINISHED_UPGRADE}" || true
  now="$(database_version)" || return 0
  if [ "${now}" != "${old}" ]; then return 0; fi

  # In this order, so that if this is cut off too, the next run does the rest. And not with
  # `compose start`, which runs the new migration first if its container is a new one.
  if [ -n "$(docker ps --all --quiet --no-trunc --filter "id=${server:-none}")" ]; then
    docker start "${server}" > /dev/null
  fi
  # The dump is of what is in the database anyway.
  rm -f "${before}" "${before}.partial" "${before}.checks" "${UNFINISHED_UPGRADE}"
  echo "An upgrade was cut off before it changed anything, so the old version goes on."
}

# What `server-sync` has deployed, and what could not be. Each try to upgrade the
# database takes the site down for a while, so it leaves the latter alone until somebody
# runs `server-up`, or there is something newer.
DEPLOYED="${STACK}/.sync.deployed"
REFUSED="${STACK}/.sync.refused"

# Runs server/src/admin.ts inside the running server container.
#
# In the container because that is where the database is reachable from: it
# sits on compose's private network with no published port. `-T` keeps this
# usable in a pipe and from a script.
#
# With --password before the command it asks for a password, or reads a line, and passes that
# on. It is never an argument, which everyone else on this machine could see in the list of
# processes. And it comes first, since an older server would take it for the password at the end.
#
# Otherwise stdin is closed on purpose. `exec` forwards it to the container, so without
# this, a command run before a prompt eats the answer that prompt was about to read, and
# user-delete's confirmation sees EOF.
admin() {
  require_server
  local typed=''
  if [ "$1" = --password ]; then
    # As it is typed, spaces around it included. It fails without a line break at the end,
    # but has the password.
    IFS= read -rsp 'Password: ' typed || true
    if [ -t 0 ]; then echo >&2; fi
  fi
  compose exec -T server node_modules/.bin/tsx server/src/admin.ts "$@" \
    < <(printf '%s' "${typed}")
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

# Reads one setting from the .env of the stack.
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
  value="$(grep -E "^${name}=" "${STACK}/.env" 2>/dev/null | tail -n 1 | cut -d= -f2- || true)"
  printf '%s' "${value:-${fallback}}"
}

# Prints the port that the site is on. The setting may have an address in front of it,
# as in 127.0.0.1:8080, which keeps other machines out.
web_port() {
  local setting
  setting="$(env_value WEB_PORT 8080)"
  printf '%s' "${setting##*:}"
}
