// vite.config.ts
import { readFileSync } from 'fs'
import { resolve } from 'path'
import { defineConfig } from 'vitest/config'

import vue from '@vitejs/plugin-vue'
import { schemeParserPlugin } from './scripts/vite-plugin-scheme-parser.mjs'
import { libSourcesPlugin } from './scripts/vite-plugin-lib-sources.mjs'
import { flattenHtmlPlugin } from './scripts/vite-plugin-flatten-html.mjs'
import { devFlatHtmlPlugin } from './scripts/vite-plugin-dev-flat-html.mjs'
import { devServerConfigPlugin } from './scripts/vite-plugin-dev-server-config.mjs'

// Read the version from package.json directly so it's correct regardless of
// how the build/test runner was launched. `npm_package_version` is only set by
// the npm lifecycle (`npm run ...`), not by IDE test runners or a bare
// `vitest`, so relying on it alone leaves APP_VERSION as 'unknown' there.
const pkg = JSON.parse(
  readFileSync(resolve(import.meta.dirname, 'package.json'), 'utf-8'),
) as { version?: string }

/** Exported for vite.config.embed.ts, so both builds stamp the same version. */
export const AppVersion =
  process.env.npm_package_version ?? pkg.version ?? 'unknown'

/**
 * The plugins that make Scamper's own sources compile -- the generated Lezer
 * parser, the `.scm` standard library, and Vue's single-file components.
 * Shared with vite.config.embed.ts, which builds the same sources a second
 * time as the reading-widget bundle and must not drift from this one.
 */
export function sourcePlugins() {
  return [schemeParserPlugin(), libSourcesPlugin(), vue()]
}

// The single source of truth for the HTML entry points, so the build input,
// the production flattening (flattenHtmlPlugin), and the dev server's flat
// layout (devFlatHtmlPlugin) all stay in sync. Each app's entry lives next to
// its source; the build flattens them to distinct top-level basenames.
const ideEntry = 'src/app/web/index.html'
//
// A key is also the `[name]` in `entryFileNames` below, so it names a chunk in
// `assets/`. `embed.html`'s key is therefore *not* `scamper-embed`, however
// natural that looks beside its directory: `dist/scamper-embed-<version>.js` is
// the self-contained bundle a reading on another site includes, and an
// `assets/scamper-embed-<version>.js` sitting next to it is a chunk that
// imports three siblings and works only inside the deployment. Someone
// embedding Scamper found that one first and reported the bundle as broken.
// Since #704 the two differ only by directory, which is what makes this rule
// binding rather than tidy -- see scripts/embed-bundle-name.mjs.
// The key names the page instead, which is what it actually is.
export const htmlEntries: Record<string, string> = {
  'scamper-docs': 'src/app/docs/docs.html',
  'scamper-ide': ideEntry,
  'scamper-transcript-demo': 'src/app/web/embed/embed.html',
  'scamper-search': 'src/app/search/search.html',
  'scamper-files': 'src/app/files/files.html',
  'scamper-projects': 'src/app/projects/projects.html',
  'scamper-labs': 'src/app/labs/labs.html',
  'scamper-admin': 'src/app/admin/admin.html',
}

// `vite --mode server` (i.e. `npm run dev:memory`) runs the front end against the
// back end in `server/`. Everything below is off in the default `npm run dev`,
// which knows nothing of a server and stays on local storage.
//
// The dev server proxies the API rather than letting the browser call
// localhost:3000 directly, so a dev checkout is single-origin exactly as
// production is -- one host serving the static site and /api alike. That keeps
// cookies, SameSite, and CORS from behaving one way in dev and another in
// production, which is the failure this whole arrangement exists to avoid.
const API_PREFIX = '/api'
const devServerPort = process.env.SCAMPER_SERVER_PORT ?? '3000'

export default defineConfig(({ mode, command }) => ({
  build: {
    rolldownOptions: {
      input: Object.fromEntries(
        Object.entries(htmlEntries).map(([name, path]) => [
          name,
          resolve(import.meta.dirname, path),
        ]),
      ),
      output: {
        entryFileNames: `assets/[name]-${AppVersion}.js`,
        chunkFileNames: `assets/[name]-${AppVersion}.js`,
        assetFileNames: `assets/[name]-${AppVersion}.[ext]`,
      },
    },
  },

  plugins: [
    ...sourcePlugins(),
    devFlatHtmlPlugin(Object.values(htmlEntries), ideEntry),
    // Vite drops falsy entries, so this is "only in `--mode server`".
    mode === 'server' && devServerConfigPlugin(`${API_PREFIX}/v1`),
    flattenHtmlPlugin(),
  ],

  server:
    mode === 'server'
      ? {
          proxy: {
            [API_PREFIX]: {
              // Where a server without sign-in listens.
              target: `http://127.0.0.1:${devServerPort}`,
              // Keep the browser's Host header: the back end sees the request
              // as same-origin, which is what it will be in production.
              changeOrigin: false,
              // The live channel (server/src/live.ts).
              ws: true,
            },
          },
        }
      : {},

  define: {
    APP_VERSION: JSON.stringify(AppVersion),
    // A build ships the standard library precompiled (src/lib/index.ts, #489);
    // the dev server and Vitest, which share this config, compile it instead.
    ...(command === 'build' ? { PRECOMPILED_STDLIB: 'true' } : {}),
  },

  test: {
    environment: 'jsdom',
    // A timeout is a hang detector, not an assertion that a test is fast: a
    // loaded runner is routinely 10x slower than an idle one, and vitest's 5s
    // default is short enough that work taking a second idle fails on it
    // (#536). Named here rather than per test, so a test with no budget of its
    // own still has one a reader can find.
    testTimeout: 20_000,
    // `beforeAll(initialize)` compiles the standard library, so the default
    // 10s is a wall-clock claim about the machine too.
    hookTimeout: 20_000,
    setupFiles: './test/setup.ts',
    // *.browser.test.ts files need a real browser's Canvas2D/font-metrics
    // implementation and run separately via `npm run test:browser` (see
    // test/vitest.browser.config.ts) -- excluded here since they'd fail under
    // jsdom's stubbed-out canvas support. .claude holds agent git worktrees
    // (separate checkouts); never collect tests from them.
    exclude: [
      '**/node_modules/**',
      '**/.git/**',
      '**/.claude/**',
      '**/*.browser.test.ts',
    ],
    coverage: {
      provider: 'v8',
      reporter: ['lcov'],
    },
  },
}))
