# Build note: the API boundary inside Rackmac.app (BUNDLE, 2026-12-18)

_Piece BUNDLE of `docs/PLAN-2026-12-18-BEYOND-EMACS.md`. Built from `main` `b4b540d` on macOS with Racket 9.3 (CS),
`racket tools/build-mac-app.rkt --work <worktree>/dist/build --smoke`, about five minutes a build. Not signed or
notarized (#20)._

## What a built app did before this piece

A probe extension (`<RACKMAC_HOME>/ext/probe.rkt`) ran inside the bundle built from `b4b540d`, through the normal
loader, under `RACKMAC_SMOKE=1`. It asked the running module name resolver how requirements resolve, and the
Activity log what failed.

**How raco exe names the embedded modules.** Each one is named after its collection path. `compiler/embed.rkt`'s
`generate-file-mod-name` makes `#%embedded:<lib path without .rkt>:`, and a submodule is `(name sub)`. Every spelling
of a requirement resolves to that one name:

| Requirement from an extension | Resolved name |
|---|---|
| `rackmac/editor`, `(lib "rackmac/editor.rkt")`, `(quote \|#%embedded:rackmac/editor:\|)` | `#%embedded:rackmac/editor:` |
| `rackmac/api` | `#%embedded:rackmac/api:` |
| `(submod rackmac/api reader)` | `(#%embedded:rackmac/api: reader)` |
| `rackmac/lang/reader`, `rackmac/ext/tags`, `rackmac/text-engine/document`, `rackmac/code/colorers` | `#%embedded:rackmac/<same path>:` |
| `rackmac-text`, `rackmac-markdown` | `#%embedded:rackmac-text/main:`, `#%embedded:rackmac-markdown/main:` |
| `racket/list`, `racket/gui/base` | `#%embedded:racket/list:`, `#%embedded:racket/gui/base:` |
| `(file "/nonexistent/rackmac/editor.rkt")` | that path (no such file) |

**What an extension could require.** Everything embedded. `rackmac/editor`, `(lib "rackmac/editor.rkt")`,
`rackmac/commands`, `rackmac/ext/tags`, `rackmac-text` and the quoted embedded name all loaded. `eval.rkt` gave up
when `here` was `#f`: both lists were empty and the check passed everything through.

**What an extension can reach at all.** Only what raco exe embedded: the app's own modules (every module the app
requires, so all of `rackmac/` that `app.rkt` reaches, plus `rackmac-text`, `rackmac-markdown` and `rackmac-docx`),
the `++lib` libraries (`rackmac/api`, `rackmac/lang/*`, `racket/base/lang/reader`, `racket/date`), and the Racket
libraries those use. A collection nothing embeds fails with "collection not found". There is no collection
directory to fall back on.

**The built-in extensions did not load.** The Activity log said `matters.rkt failed: instantiate: unknown module`, and
the same for `tags.rkt`. `load-builtin-extensions!` requires `(quote |#%embedded:rackmac/ext/matters:|)` in the
extensions' fresh module registry. raco exe declares the embedded modules only in the app's own registry, and the
resolver wrapper that shares embedded libraries (`share-embedded-libraries`) handles library paths and lookups made
by embedded modules, not a quoted name with no `rel`. The smoke test passed anyway, since it never looked at the
built-ins. PLATFORM §9.2 M9 had said this path was never checked.

## The loader now

Inside the bundle, `load-extension!` first attaches a built-in's **declaration** (not an instance) from the app's
registry into the extensions' namespace, with `namespace-attach-module-declaration` (`declare-from-app!`). This runs
only when the module spec is an embedded `(quote name)`. In a checkout the spec is a file and nothing changes. The
built-in is then instantiated afresh in the extensions' registry, and again after a reload drops that namespace. The
modules it requires that the namespace already holds as the app's instances (`rackmac/api` and the core behind it,
attached by `make-editor-namespace`) stay the app's. The **builtins** smoke check below shows that sharing held. The
built-ins require nothing else under `rackmac/`: Matters takes `racket/list`, `racket/string`, `racket/file`,
`racket/path`, `get-text-from-user` from `racket/gui/base` and `../api.rkt`; Tags takes `racket/list`, `racket/string`
and `../api.rkt`. `racket/gui/base`, `racket/list` and `racket/string` are attached as the app's instances.
`racket/file` and `racket/path` may get their own instances in the extensions' registry, which is harmless for
libraries without state.

## The check now

`eval.rkt` has one rule for both places. `core-name` turns a resolved module name into its path inside `rackmac/`
(`"editor.rkt"`, `"lang/reader.rkt"`, `"ext/tags.rkt"`), or `#f`. A checkout reads it by file identity, as before,
so the case, `..` and symlink spellings are still caught. In the bundle it reads it from the embedded name. The
prefix (`#%embedded:rackmac/`) comes from `eval.rkt`'s own embedded name, so it is not hard-coded. The core name
alone then decides: `ext/` is not core, `api.rkt` and `lang/` are public, the rest is private. The refusal message is
built from the core name, so it is byte for byte the checkout's:

    require: extensions may only use rackmac/api, not the private core module editor.rkt

The requiring side uses the same rule. A lookup made by an embedded core module (`rel` = `#%embedded:rackmac/api:`,
for example a macro from the API) is core, and allowed. A lookup from an extension's file, or from an embedded
built-in under `ext/`, is not.

**What the check does not see in the bundle.** A built-in's own requirements were resolved when raco exe embedded
it. Instantiating it later in the extensions' registry does not resolve them again, so the check never sees what
`ext/matters.rkt` itself requires inside the app. The checkout's check and `tests/layer-lint-test.rkt` (the `ext`
layer may require only `rackmac/api`) hold that line at build time.

## Tests

- `tests/lang-test.rkt`, "inside Rackmac.app the check reads raco exe's embedded names, with the same message". It
  sets the bundle's prefix (`embedded-prefix`, from the `for-tests` submodule) and checks `core-name` on embedded
  names: core, public, `ext/`, another package, a submodule. It then loads init files that require
  `(quote |#%embedded:rackmac/editor:|)` and two other private names through the real loader and resolver. They are
  refused with the checkout's message. `api`, `lang/rackmac` and `ext/tags` are not refused as private.
- `rackmac/smoke.rkt`: two new checks, run in the bundle by `--smoke` and in a checkout by `tests/smoke-test.rkt`
  (which now asserts both lines):
  - **builtins**: every built-in (`builtin-extension-names`) is in `loaded-extensions` and registered something. It
    registered in THIS app: Show Matters is in the running command registry and runs (the Matters panel opens), and
    the Tags panel is in the running panel registry and lists its rows. (Tags adds no hook, so its panel is what
    is checked.) A built-in given a second copy of `rackmac/api` would pass the first test and fail these. Then
    `load-init!` must load both again, registering again: an instance kept from before would run nothing.
  - **boundary**: an extension file (written to a temporary folder, not `ext/`) that requires `rackmac/editor` is
    refused, with the message above. It runs last, because a refusal is logged as a failure and `last-activity`
    reports the newest one.

## After this piece

Rebuilt from `0273310` with `--work <worktree>/dist/build --smoke`. The bundle is
`<worktree>/dist/Rackmac.app` (108.9 MB, not committed). Every smoke check passed:

    smoke: builtins ok matters.rkt (6 registered), tags.rkt (2 registered); Show Matters ran, Tags listed 0 rows, a reload loaded both again
    smoke: boundary ok an extension requiring rackmac/editor is refused

The same probe extension, against the new bundle:

| Requirement | Before (`b4b540d`) | After (`0273310`) |
|---|---|---|
| `rackmac/editor`, `(lib "rackmac/editor.rkt")`, `(quote \|#%embedded:rackmac/editor:\|)`, `(submod rackmac/editor)` | loaded | refused: `require: extensions may only use rackmac/api, not the private core module editor.rkt` |
| `rackmac/commands`, `rackmac/eval`, `rackmac/text-engine/document` | loaded | refused, naming `commands.rkt`, `eval.rkt`, `text-engine/document.rkt` |
| `rackmac/api`, `rackmac/lang/reader`, `rackmac-text`, `racket/list` | loaded | loaded |

The Activity log, read by the probe just after the built-ins load:
- Before: `matters.rkt failed: instantiate: unknown module` and `tags.rkt failed: instantiate: unknown module`.
- After: no failure. The only line is `Loaded 1 extension file`, which is the probe itself, read on the smoke
  check's reload.

**Known limits.**
- In a checkout the **boundary** smoke check needs `rackmac/editor` to resolve as a collection: the package is
  installed or linked, or the collection path includes the checkout, as `tests/smoke-test.rkt` sets it. Otherwise
  it fails with "collection not found" rather than the refusal.
- "Tags listed 0 rows" alone does not tell the app's Library index from an empty second copy. Tags' panel being in
  the app's panel registry (`find-panel`) is the evidence of sharing for Tags. Not verified: Tags' rows against a
  Library with tags in the bundle.
- No checkout test runs the loader's bundle path (`declare-from-app!`): only a built bundle can, and `--smoke`
  does.
- The `raco exe` naming scheme (`#%embedded:<lib path>:`) is Racket 9.3's `compiler/embed`, not a documented
  promise. If it changes, the **boundary** smoke check fails the build. That is the intended alarm.
