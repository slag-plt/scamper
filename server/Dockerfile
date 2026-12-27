# The Scamper file server (issue #357).
#
# Built from the repository root, not from server/, because the server shares
# three modules with the front end -- src/fs/fs.ts, src/history/policy.ts and
# src/live/text.ts -- and sharing them is what keeps the two halves agreeing on
# what a hidden file is, when a save is worth recording, and what of a file's text
# a shared document holds. Build with:
#
#   docker compose build          (or: docker build -f server/Dockerfile .)

FROM node:22-alpine AS deps

WORKDIR /app

# Only the manifests first, so a change to source code does not re-run the
# install. `--omit=dev` and the workspace filter together mean the image gets
# what server/package.json lists -- not Vite, Vue, Playwright, or any of the front
# end's build tooling.
COPY package.json package-lock.json ./
COPY server/package.json ./server/
# --ignore-scripts skips the root postinstall, which generates the parser and
# library sources for the *front end* using devDependencies this image does not
# have. Nothing the server runs needs them.
#
# This image is larger than it looks like it should be: ~173 MB of node_modules,
# including Playwright and Vite. They arrive because better-auth
# declares eighteen optional peerDependencies (pg, mongodb, drizzle-orm,
# vitest, and so on, for the databases and frameworks it can integrate with),
# npm installs optional peers by default, and the lockfile therefore marks those
# packages `devOptional` -- reachable as a dev dependency *and* as an optional
# one. npm keeps such a package unless both are omitted.
#
# `--omit=optional` alongside `--omit=dev` does cut it to 57 MB and the server
# still starts -- but it also drops `@esbuild/linux-x64`, because esbuild ships
# its platform binaries as optional dependencies, and tsx needs esbuild. So it
# cannot be used while the runtime is tsx.
#
# The way out is to stop shipping tsx: compile to JavaScript in a build stage
# and run plain `node`, leaving only what server/package.json lists. That is a real
# change -- these are ESM sources whose relative imports carry no file
# extensions, so it needs a module-resolution decision, not just a `tsc` call --
# and it is worth doing deliberately rather than as a size tweak.
RUN npm ci --omit=dev --ignore-scripts --workspace @scamper/server

FROM node:22-alpine AS runtime

WORKDIR /app
ENV NODE_ENV=production

# For mariadb-dump, with which administrators download a copy of the database (#920). Alpine
# has it in the version of the database that docker-compose.yml names, or close to it. It
# adds about 50 MB.
RUN apk add --no-cache mariadb-client

COPY --from=deps /app/node_modules ./node_modules
COPY package.json ./
COPY server/ ./server/

# The only parts of the front end the server may import. Copying these rather than
# all of src/ keeps the boundary visible: an import from anywhere else in src/ fails
# the build here, which is the same rule eslint.config.mjs enforces at review time.
COPY src/fs/ ./src/fs/
COPY src/history/ ./src/history/
COPY src/live/text.ts ./src/live/

# Runs the TypeScript directly, as `npm run dev:server` does. The server is a
# few hundred lines with no build step of its own, and one way of running it in
# both places is worth more here than a compile stage.
#
# As a module of node's rather than with the `tsx` command, which stands between
# Docker and the server: it can end a busy one before it has finished.
USER node
EXPOSE 3000
CMD ["node", "--import", "tsx", "server/src/index.ts"]

# --- Migrations ---------------------------------------------------------------
#
# BetterAuth owns the user/session/account/verification tables and its CLI
# creates them; ours reference `user`, so migrate.ts makes them after that, and
# brings older ones up to date. It is a separate stage because that CLI drags in
# Babel, Prettier and more -- worth carrying for a container that runs for two
# seconds at deploy time, not for the one serving requests.
#
# docker-compose.yml runs this to completion before starting the server, and
# scripts/server/db-migrate before the server is replaced.
FROM node:22-alpine AS migrate

WORKDIR /app
COPY package.json package-lock.json ./
COPY server/package.json ./server/
# --ignore-scripts for the same reason as above.
RUN npm ci --ignore-scripts --workspace @scamper/server

COPY server/ ./server/
COPY src/fs/ ./src/fs/
COPY src/history/ ./src/history/

# `-y` because there is no one to confirm at deploy time. Both find nothing to do on
# a database that is up to date, so they can run on every start.
CMD ["sh", "-c", "node_modules/.bin/auth migrate --config server/src/auth-config.ts -y && node --import tsx server/src/migrate.ts"]
