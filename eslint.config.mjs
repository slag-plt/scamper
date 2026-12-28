import eslint from '@eslint/js'
import { defineConfig, globalIgnores } from 'eslint/config'
import tseslint from 'typescript-eslint'
import globals from 'globals'
import eslintConfigPrettier from 'eslint-config-prettier/flat'
import 'eslint-plugin-only-warn'
import vueEslint from 'eslint-plugin-vue'

// Shared because the src-only block at the bottom extends it: flat config
// *replaces* a rule's options rather than merging them, so restating
// `no-restricted-syntax` there would otherwise drop this entry.
const restrictedSyntax = [
  {
    selector: 'PrivateIdentifier',
    message: 'Use the `private` modifier instead of `#` to enforce privacy.',
  },
]

// The browser globals Node does not define, spelled out rather than wildcarded
// on `HTML*` so a local class such as `HTMLDisplay` is not swept up -- add one
// when src/ starts using it. `DOMException`, `Blob` and `Event` are
// deliberately absent: Node declares those.
const domClass =
  '/^(HTML[A-Za-z]*Element|SVG[A-Za-z]*Element|Element|Node|Text|Document|DocumentFragment|DOMParser|Window|CanvasRenderingContext2D|ImageData|ImageBitmap|AudioNode|AudioContext|BaseAudioContext|AudioBuffer|AudioBufferSourceNode|GainNode|OscillatorNode|DelayNode|BiquadFilterNode|MediaStream)$/'

/**
 * A bare `instanceof` against a DOM class, i.e. one not behind a `typeof`.
 *
 * `v instanceof HTMLElement` reads its right operand as an ordinary identifier,
 * so where nothing declares the class -- the CLI, a Node test, Gradescope --
 * the *test* is a `ReferenceError` rather than a `false`, taking down whatever
 * it was deciding. #508 fixed six predicates that way, #514 `toString`, and
 * #535 the rest; this is what stops the next one being written.
 *
 * The guarded form is `typeof HTMLElement !== 'undefined' && v instanceof
 * HTMLElement`. The selector accepts any `instanceof` under a logical operator
 * whose left side is a `typeof` comparison, so the negated spelling -- `typeof
 * X === 'undefined' || !(v instanceof X)` -- passes too. It cannot check that
 * the name guarded is the name tested; only a custom rule could. That is also
 * why the exemption stays a plain descendant one (#595): a guard naming the
 * wrong class escapes with or without an intervening callback, so narrowing
 * the scope would close nothing and would risk flagging honest nesting.
 *
 * Where the surrounding function genuinely needs a browser the answer is
 * `requireBrowser()` (src/js/browser.ts, #516) and *not* a guard, which would
 * turn a clear "needs a browser" error into a silently wrong `false`. Such a
 * site stays bare and disables this rule on the line, with that as the reason.
 *
 * Exported so test/regressions/dom-instanceof-lint-rule.test.ts pins the real
 * selector rather than a copy of it. ESLint reads the default export only, so
 * the named one costs nothing here.
 */
export const domClassInstanceof = {
  selector: [
    "BinaryExpression[operator='instanceof']",
    // The right operand, named bare (`v instanceof HTMLElement`) or qualified
    // (`v instanceof window.HTMLElement`). Neither name is declared off the
    // browser, so both throw rather than answering false (#595).
    `:matches([right.name=${domClass}],[right.property.name=${domClass}])`,
    // Under a guard, in either spelling of the comparison: `typeof X !==
    // 'undefined'` and the yoda `'undefined' !== typeof X`. No rule forbids
    // the latter, so keying on one side alone flagged correct code (#595).
    ":not(LogicalExpression:matches([left.left.operator='typeof'],[left.right.operator='typeof']) *)",
  ].join(''),
  message:
    "A DOM class is not declared outside the browser, so a bare `instanceof` against one throws there instead of answering false. Guard it with `typeof X !== 'undefined' &&`, or -- if the function needs a browser at all -- call requireBrowser() and disable this rule on the line, with that as the reason.",
}

export default defineConfig(
  eslint.configs.recommended,
  tseslint.configs.strictTypeChecked,
  tseslint.configs.stylisticTypeChecked,
  ...vueEslint.configs['flat/recommended-error'],
  {
    files: ['*.vue', '**/*.vue'],
    languageOptions: {
      parserOptions: {
        parser: tseslint.parser,
      },
      globals: {
        ...globals.browser,
        APP_VERSION: 'readonly',
      },
    },
  },
  eslintConfigPrettier,
  [
    globalIgnores([
      'dist/*',
      // A few lines that pages load as they are, and no tsconfig.json covers.
      'public/js/*',
      'types/*',
      'coverage/*',
      // Agent worktrees (git worktrees created under .claude/) are separate
      // checkouts; never lint into them.
      '.claude/**',
      // Vendored WebAudioFont, carried as-is and opening with `@ts-nocheck`.
      // The pattern used to read `src/js/webaudiofont/*` and so matched
      // nothing: the file moved under `music/` in fe89945 and the ignore did
      // not follow, leaving 622 warnings from code we do not maintain. The
      // wrapper beside it, `webaudiofont.ts`, is ours and stays linted.
      'src/js/music/webaudiofont/WebAudioFontPlayer.ts',
      'src/scheme/generated/*',
      'src/lib/generated/*',
    ]),
  ],
  {
    languageOptions: {
      parserOptions: {
        projectService: {
          // Only the config files at the repository root land here.
          // Everything in scripts/ is covered by scripts/tsconfig.json --
          // this list is capped at eight entries, and silently breaks
          // linting for every file in it once exceeded.
          allowDefaultProject: [
            'eslint.config.mjs',
            'vite.config.ts',
            'vite.config.embed.ts',
          ],
          // Which tsconfig those files are typed against. Without this they
          // fall to an inferred project with no `allowJs`, so every `.mjs`
          // plugin import resolved to nothing and each plugin call read as an
          // unsafe call of an unresolved type (#154).
          defaultProject: 'scripts/tsconfig.json',
        },
        tsconfigRootDir: import.meta.dirname,
        extraFileExtensions: ['.vue'],
      },
    },
  },
  {
    files: [
      'vite.config.ts',
      'vite.config.embed.ts',
      'scripts/generate-parser.mjs',
      'scripts/vite-plugin-inline-css.mjs',
      'scripts/vite-plugin-scheme-parser.mjs',
      'scripts/generate-lib-sources.mjs',
      'scripts/vite-plugin-lib-sources.mjs',
      'scripts/vite-plugin-flatten-html.mjs',
      'scripts/vite-plugin-dev-root-redirect.mjs',
      'scripts/vite-plugin-dev-server-config.mjs',
      'scripts/dev-memory.mjs',
      'scripts/server/test-content.mjs',
    ],
    languageOptions: {
      globals: {
        ...globals.node,
      },
    },
  },
  {
    files: ['server/**/*.ts'],
    languageOptions: {
      globals: {
        ...globals.node,
      },
    },
  },
  // The client/server boundary. `server/` is a workspace of this repo, so npm
  // hoists its dependencies into the root node_modules and nothing physically
  // stops a Vue component from importing `better-auth`. These two rules are
  // what keep the split real rather than merely conventional.
  {
    files: ['src/**/*.ts', 'src/**/*.vue'],
    rules: {
      '@typescript-eslint/no-restricted-imports': [
        'warn',
        {
          patterns: [
            {
              // Anchored on the workspace's source directory, not on the
              // bare name: these globs match a path segment anywhere (as
              // .gitignore does), so `**/server` would also catch the client's
              // own src/fs/server.ts and src/history/server.ts.
              group: ['**/server/src'],
              message:
                'The client must not import server code. The two share only the contracts in src/fs/fs.ts, src/history/policy.ts and src/live/text.ts, which the server imports from here -- not the other way around.',
            },
          ],
        },
      ],
    },
  },
  {
    files: ['server/**/*.ts'],
    rules: {
      '@typescript-eslint/no-restricted-imports': [
        'warn',
        {
          patterns: [
            {
              // Type-only imports are erased at compile time, so they create no
              // runtime coupling and cannot drag browser code into the server.
              // Everything below concerns *value* imports.
              //
              // Spelled as a list of what is forbidden rather than "all of src/
              // except the shared bits", because these globs follow .gitignore
              // semantics: a pattern matches a path segment anywhere and
              // everything beneath it, and the `!` negation this rule accepts
              // does not re-admit a descendant. So the exceptions are expressed
              // by leaving them off. Add a line when src/ grows a top-level
              // directory the server should not reach into.
              //
              // Three modules are omitted deliberately -- the only ones the
              // server may take values from:
              //
              //   src/fs/fs.ts        the FS interface, the FileEntry shape,
              //                       and what counts as a user's own file
              //   src/history/policy  when a save is worth recording
              //   src/live/text.ts    what of a file's text a shared document holds
              //
              // Sharing them is what stops the two halves drifting on questions
              // like what "hidden" means or how long the merge window is. All
              // are pure: no DOM, no fetch, no storage.
              //
              // Their neighbours in src/fs/ are not lint-blocked, but importing
              // one fails the server's typecheck, whose tsconfig omits the DOM
              // lib they depend on. That is an error, not a warning.
              group: [
                '**/src/app/*',
                '**/src/js/*',
                '**/src/lib/*',
                '**/src/lpm/*',
                '**/src/scheme/*',
                '**/src/theme/*',
                '**/src/history/flat-file',
                '**/src/history/history',
                '**/src/history/index',
                '**/src/history/none',
                '**/src/history/server',
                '**/src/live/document',
                '**/src/live/open-file',
                '**/src/scamper',
                '**/src/utils',
              ],
              allowTypeImports: true,
              message:
                'The server may import *types* from src/ (use `import type`), but values only from src/fs/fs.ts, src/history/policy.ts and src/live/text.ts -- the rest of src/ is browser code.',
            },
          ],
        },
      ],
    },
  },
  {
    rules: {
      '@typescript-eslint/no-unused-vars': [
        'warn',
        {
          argsIgnorePattern: '^_',
          varsIgnorePattern: '^_',
          caughtErrorsIgnorePattern: '^_',
        },
      ],
      // A number in a template string is ordinary JavaScript, and reads far
      // better than `${n.toString()}` -- `rgb(${r} ${g} ${b})` being the case
      // that settled it. This is typescript-eslint's own default for the rule;
      // strictTypeChecked is what turns it off (#154).
      //
      // N.B. `allowAny` is restated because naming the rule again resets every
      // option it does not mention, and strictTypeChecked's `allowAny: false`
      // is worth keeping: an `any` in a template is a hole, where a number is
      // just a number.
      '@typescript-eslint/restrict-template-expressions': [
        'warn',
        { allowNumber: true, allowAny: false },
      ],
      // `Y.Text.toString` is its text, which its types do not say. The others
      // are the rule's own.
      '@typescript-eslint/no-base-to-string': [
        'warn',
        { ignoredTypeNames: ['Error', 'RegExp', 'URL', 'URLSearchParams', 'YText'] },
      ],
      quotes: ['warn', 'single', { avoidEscape: true }],
      semi: ['warn', 'never'],
      'lines-between-class-members': [
        'warn',
        'always',
        { exceptAfterSingleLine: true },
      ],
      'padding-line-between-statements': [
        'warn',
        { blankLine: 'always', prev: 'function', next: '*' },
        { blankLine: 'always', prev: '*', next: 'function' },
      ],
      'no-restricted-syntax': ['warn', ...restrictedSyntax],
    },
  },
  // Shipping code only. A test names the environment it wants in its header
  // (`@vitest-environment`), so a DOM global there is either present or the
  // test is wrong; src/ has no such declaration and must hold either way.
  {
    files: ['src/**/*.ts', 'src/**/*.vue'],
    rules: {
      'no-restricted-syntax': [
        'warn',
        ...restrictedSyntax,
        domClassInstanceof,
      ],
    },
  },
)
