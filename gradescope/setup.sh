#!/usr/bin/env bash

# Builds the Gradescope autograder image (issue #404): installs Node and a
# checkout of Scamper, so `run_autograder` has a CLI to run the harness with.
# Gradescope runs this once, as root, when the autograder is uploaded --- never
# per submission --- so everything slow belongs here rather than there.

set -euo pipefail

# Which Scamper to grade with. `main` is the latest; set this to a commit, with
# all 40 of its digits, to pin a semester, so a merge to main cannot change how
# work already submitted is graded.
SCAMPER_REF="${SCAMPER_REF:-main}"
SCAMPER_REPO="${SCAMPER_REPO:-https://github.com/slag-plt/scamper.git}"
SCAMPER_DIR=/autograder/scamper

apt-get update
apt-get install -y --no-install-recommends ca-certificates curl git

# The base image is Ubuntu 22.04, whose packaged Node is far too old for
# Scamper's toolchain; take Node from NodeSource instead. Keep this matching the
# version CI builds with (.github/workflows/node.js.yml) -- nothing else checks
# that an autograder image can still build, so a dependency that raises its
# engine requirement would break every course's build with no warning.
curl -fsSL https://deb.nodesource.com/setup_22.x | bash -
apt-get install -y --no-install-recommends nodejs

# Not `git clone --branch`, which takes no commit.
git init --quiet "${SCAMPER_DIR}"
git -C "${SCAMPER_DIR}" fetch --depth 1 "${SCAMPER_REPO}" "${SCAMPER_REF}"
git -C "${SCAMPER_DIR}" checkout --quiet FETCH_HEAD

# A full install, not --production: the CLI runs under `tsx` and Scamper's
# postinstall generates the parser and the library sources, both of which live
# in devDependencies.
cd "${SCAMPER_DIR}"
npm install

# Fail at build time, not on a student's first submission, if any of that went
# wrong, or if this Scamper is too old for the options that run_autograder uses.
echo '(+ 1 1)' > /tmp/scamper-smoke.scm
npx tsx src/app/cli/index.ts --ignore-set-renderer --folder /tmp \
  /tmp/scamper-smoke.scm
rm /tmp/scamper-smoke.scm
