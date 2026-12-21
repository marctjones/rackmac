# EXT-LOADER: design note (2026-12-19, on `train/w7-services` `c11f3aa`)

The brief is §10's EXT-LOADER (`docs/PLAN-2026-12-18-BEYOND-EMACS.md`) and hard-parts §3.2. This note settles the six
questions the brief asks, and four things reading the code turned up that the brief does not mention (§7). Items
marked **Lead:** need an answer before code.

## 0. First: Rackmac.app has loaded no extension since MD-LIB (a bug on `main`)

The brief's first check (§6) found it. On this base, unmodified, `racket tools/build-mac-app.rkt --smoke` FAILS:
init.rkt, `<config>/ext/` and every built-in are refused with "extensions may not require the library
rackmac-markdown/ directly: use rackmac/markdown-api". It came in with MD-LIB (`42dadc1`, on `main`). Cause and the
one-line fix are in §6; with the fix all nine smoke checks pass. **Lead:** I make it my first commit, with a test
that fails without it (driving the resolver's rule with an embedded rackmac-markdown name as the *requirer*;
`library-of` on that name already passes, so testing it alone proves nothing), unless you want it as a fix piece
of its own ahead of me.

## 1. The folder rule

- An extension is either one file, `ext/<name>.rkt`, or a folder, `ext/<name>/main.rkt` plus any other modules in
  `ext/<name>/` (subfolders included). The same rule for the built-ins (`rackmac/ext/`) and for the person's
  (`<config>/ext/`): `extension-files` lists `ext/*.rkt` and then `ext/*/main.rkt`, in name order. A folder without
  `main.rkt` is skipped and the Activity log says why.
- **The lint** (`tools/layers.rkt`, `edge-rule`): from a module in `rackmac/ext/<name>/`, a require of another module
  under `rackmac/ext/<name>/` is fine; any other `rackmac/` module except the public ones is refused, as today. The
  message for a require of another extension: "one extension never requires another: what two extensions share
  goes in a public library in core". A single-file extension has no folder, so it may require nothing under `ext/`.
- **The loader** (`eval.rkt`'s resolver) already lets an `ext/` module require another `ext/` module (`core-module?`
  is false for `ext/`), and the brief says only the lint changes. I leave the loader alone: for the built-ins the
  lint is enough, and refusing at load would break a person's existing `<config>/ext/a.rkt` that requires
  `ext/b.rkt` (no test does that today; a person may). **Lead:** agree? (The alternative: refuse it at load too.)
- **The person's folders:** `extension-files` also lists `<config>/ext/*/main.rkt`, so a person can write a folder
  extension the same way. **Lead:** agree, or built-ins only for now?
- The extension's name is the file's name without `.rkt`, or the folder's name: `matters`, `tags`, `markdown-inline`.
  **Today the names are `"matters.rkt"` and `"tags.rkt"`** (`file-name-from-path`), which `smoke.rkt`, `matters-test`
  and `lang-test` compare against. I keep the `.rkt` form for single files (no churn) and use the folder's name for a
  folder (`"markdown-inline"`), since `"main.rkt"` names nothing. **Lead:** or drop `.rkt` everywhere (3 test lines and
  `smoke.rkt`)?

## 2. The built-in list writes itself, and its order

- A macro in `eval.rkt`, `(define-builtin-extensions builtin-extensions)`, lists `ext/*.rkt` and `ext/*/main.rkt` at
  compile time (beside `eval.rkt`'s source, found from the syntax's source location) and expands to one
  `define-runtime-module-path-index` per file, so `raco exe` still embeds each, and to the list of (name . thunk)
  pairs as now. Adding `ext/x/main.rkt` edits no other file.
- **A stale `.zo`:** `raco make` does not notice a new file in a directory, so `eval_rkt.zo` compiled before
  `ext/x/` existed lists only the old ones. In a checkout (`here` is a directory) the loader therefore also reads
  `ext/` at run time and loads what is on disk; the compile-time list is what the bundle uses (its build compiles
  fresh, `build-mac-app.rkt` installs copies into a new add-on directory). The test checks both agree in a checkout.
- **`raco make` compiles every built-in** (lead w7c: the live check found `raco make main.rkt` leaves the built-ins
  stale, "instantiate-linklet: mismatch"). The listing macro lives in a small compile-time module
  (`rackmac/builtin-list.rkt`, `for-syntax` only), used twice: by `eval.rkt` for the runtime list, and by a
  `compile-deps` submodule that requires each built-in `(only-in ...)` and is never instantiated. **Not in
  `eval.rkt`:** `api.rkt`'s closure reaches `eval.rkt`, so a submodule there that requires `ext/matters.rkt` is a
  cycle (checked: "standard-module-name-resolver: cycle in loading"). **In `app.rkt`:** checked by hand: with
  `(module compile-deps racket/base (require (only-in "ext/matters.rkt") (only-in "ext/tags.rkt")))` there,
  deleting `ext/compiled/matters_rkt.zo` and running `raco make rackmac/app.rkt` brings it back and both load;
  without it, it does not come back. With FIX-LIVE-1's submodule in `main.rkt` for `app.rkt`, `raco make main.rkt`
  then reaches the built-ins. `ext-loader-test` repeats the check on a copy (delete, `raco make`, the `.zo` is there).
  **Lead:** this is one more line in `app.rkt` beyond the launch hook's call; OK?
- **Order:** essential first, then by priority, then by name. An extension declares both, optionally, in a
  submodule:

  ```racket
  (module load-order racket/base (provide priority essential?) (define priority 50) (define essential? #f))
  ```

  Default priority 100, not essential; lower loads first, ties by name (so today's order, Matters then Tags, holds).
  **Read at compile time, by the macro**, which bakes the sorted list into `eval.rkt`: checked, the bundle does not
  keep the submodule (a toy with `load-order` answered 50 in a checkout, "unknown module" inside Rackmac.app), and
  reading it at compile time also costs the launch nothing. In a checkout the run-time listing (stale `.zo`, above)
  reads it again. No API name is added (R3 stays 58). **Lead:** submodule as above, or a number in the file name
  (`ext/10-recovery/`, which also leaks into the name)?

## 3. Unload and reload (#407)

**What an extension holds:** its record (`owner.rkt`: the undos, newest first), a custodian, and a namespace.

- **Load:** `load-extension!` makes a custodian (child of the app's) and runs the require under it, so every thread,
  port, subprocess and TCP listener the extension starts *while loading* belongs to it. Threads it starts later from
  a command or hook run under whatever custodian is current then (the app's); see the limit below.
- **Unload** (`unload-extension!`, `owner.rkt`), in this order:
  1. every undo, newest first (commands, keys, hooks, kinds, modes, settings, panels, toolbar: whatever the
     registries recorded). An undo that raises is reported to the Activity log with the extension's name, not
     swallowed (today `with-handlers ([exn:fail? void])`), and the rest still run;
  2. `custodian-shutdown-all` on its custodian: its threads stop, its ports close;
  3. the record is marked unloaded (`extension-loaded?` #f); `loaded-extensions` leaves out unloaded records, and
     `eval.rkt` forgets its namespace.
- **Timers:** a custodian does not stop a `racket/gui` `timer%` (checked: after `custodian-shutdown-all` a timer kept
  firing, a thread stopped; timers belong to the eventspace). An extension that makes a timer registers its stop:
  `(register-undo! 'timer (lambda () (send t stop)))` (`register-undo!` is in `rackmac/services-api`). The README
  guide says so; the test does it. No new API.
- **Reload one** (`reload-extension! name`, `eval.rkt`): unload it, then load the same file (or embedded module) again
  in a **fresh namespace**, at the same place in the loaded list. A fresh namespace re-instantiates the entry and its
  folder's siblings; the attached core modules stay the app's own instances.
- **Namespaces: one per load batch, a fresh one per reload.** A namespace per extension costs 5.3–5.9 ms each to make
  (median of 30, three runs: attaching racket/base, racket/class, racket/gui/base, racket/list, racket/string and the
  four public modules). With wave 9's twenty-odd extensions that is over 100 ms, twice question 7's 50 ms. So the
  built-ins share one namespace at launch, the person's files share another, and only a reload of one extension
  makes it its own (a rare, interactive act, where 6 ms is nothing). The old namespace keeps the old instance's
  memory until nothing refers to it; its registrations are already undone.
- **`load-init!`** (Reload Extensions) unloads and reloads only the person's files (init.rkt, `<config>/ext/`), in a
  fresh shared namespace; built-ins that are loaded stay loaded; built-ins that are not (never loaded, or unloaded)
  load. `matters-test`'s "load-init! after unload-all brings both back" holds; `smoke.rkt`'s reload check still
  passes (its message "a reload loaded both again" becomes inaccurate; `smoke.rkt` is not mine). Enable/disable and
  remembering a disabled built-in stay #155's.
- **Who may unload (SERVICES' question):** no caller check. Extensions run with the editor's full privileges
  (`eval.rkt` says the restriction is hygiene, not a sandbox), so a check would be theatre: an extension could reach
  the same undo thunks another way. A record is not discoverable through the public API (`loaded-extensions` stays
  private; `current-extension` is one's own), so in practice an extension unloads only itself or a record it made.
  `unload-extension!` becomes idempotent (a second call does nothing) so a double unload is harmless.
- **The limit, stated:** threads and timers started after load (from a command or hook) are not the extension's
  unless it registers their stop. Wrapping every command and hook call in the extension's custodian would need
  `command.rkt` and `hook.rkt` (not mine); #407's "failure inside an extension's thread is attributed in Activity"
  is left for that follow-up.
- **The same gap for registrations:** a hook function or command runs without its extension as `current-extension`
  (`hook.rkt` keeps only the name, for slow-hook reports), so anything it *registers* later (a hook, a key, a timer's
  undo) is not recorded and survives an unload. That is exactly what an `app-launched` function does (§4). Two
  ways: (a) a convention in the README: capture `(define me (current-extension))` at load and wrap later work in
  `(parameterize ([current-extension me]) ...)`; (b) `hook.rkt` keeps the record and `run-hook` parameterizes
  `current-extension` (and the custodian) for an extension's entries only (core entries unchanged; one parameterize
  per extension hook call). **Lead:** (a) now and (b) as a follow-up (`hook.rkt` and `command.rkt` are not mine), or
  may I do (b) in `hook.rkt`?
- **#407:** I'd say it closes on: a thread and a timer (registered) started at load die on unload and on reload; core
  threads untouched; attribution of thread failures and post-load work left to the follow-up above. **Lead:** your
  call whether that closes #407 or leaves it open with a note.
- **No command** unloads or reloads one extension: `commands.rkt` is not mine. `reload-extension!` and
  `unload-extension!` are functions; List Extensions and #155's enable/disable add the buttons.

## 4. The launch hook

- Name **`app-launched`**, no arguments, public: "once per launch, after the built-in extensions and the person's
  files have loaded and before any document opens (named, recovered or restored)". An extension's
  `(add-hook! 'app-launched (lambda () (enable-...!)))` replaces a line in `app.rkt`'s `main`.
- Where: `launch-documents!` gains `#:launch-hook? [run? #f]`; `main` passes `#t`; it runs `(run-hook 'app-launched)`
  right after `(load-init!)`. Tests that call `launch-documents!` (launch-extensions-test) and Reload Extensions
  do not run it, so "off until a real run asks" (the `enable-*!` pattern) holds. One line in `hook-names.rkt`;
  `seam-test` checks the table.
- Unloading undoes what the hook function registered only under §3's (a) or (b).
- Not on reload: an extension reloaded later is past launch; if it needs its enable it can run it at load when the
  `app-launched` has already happened (a predicate `app-launched?` alongside, in `services-api`? **Lead:** that is one
  more export on SERVICES' module; or leave it to MD-3a, which is the first user).

## 5. A built-in that fails to load

- `eval.rkt` records `(failed-builtin-extensions)` (name, message), runs a new non-public hook
  `extension-load-failed (name message)`, and keeps today's Activity line.
- **The banner:** nothing in the window today can show a window-wide banner: `change-banner%` is per document and
  driven by `external-change.rkt`; `docx-banner%` lives in the Word view. Drawing one needs `frame.rkt` (a row above
  the tab content, as the change banner's), which the brief's **Not** forbids. Options:
  - **(A, recommended)** a small `ui/extension-banner.rkt` (one bar label, "Matters could not load: <message>", and a
    Show Activity button, drawn with `ui/controls/`), and about ten lines in `frame.rkt` placing it and following
    the hook. **Lead:** may I touch `frame.rkt` for that? VIEW-API-A is not in it.
  - (B) a sticky status-bar message (no `frame.rkt`), which the next message replaces: weaker than "a banner".
  - (C) record and run the hook now; CHROME draws the banner later.
- **Essential first:** `load-order`'s `essential?` sorts first (§2); none is essential today (Recovery, D3, later).
  An essential built-in that fails is named the same way; nothing stops the launch.

## 6. Does `raco exe` embed a folder extension's siblings?

The first check: a toy `rackmac/ext/toy/main.rkt` whose only content is `(require "helper.rkt")`, the sibling
registering a command, listed by hand in `eval.rkt`, built with `racket tools/build-mac-app.rkt --smoke`
(uncommitted; removed after).

**Result: yes, siblings are embedded and load fresh, but the bundle loads no extension at all today.**

1. **On this base (`c11f3aa`, unmodified) the bundle smoke run FAILS**, and has since MD-LIB (`42dadc1`, on `main`):
   init.rkt, `ext/smoke-ext.rkt` and Matters are all refused with "extensions may not require the library
   rackmac-markdown/ directly: use rackmac/markdown-api". Cause: in `restrict-to-public-api`, the requiring module
   `from` falls back to `current-module-declare-name` unless it is a path or a *core* name; in the bundle a
   rackmac-markdown module requiring its own sibling is an embedded symbol that is neither, so the library's own
   internal require is taken for the extension's. Fix, one line (`eval.rkt:286`): keep `p` when `(library-of p)` too.
   With it the smoke run passes (all nine checks). See §0.
2. **With that fix and the toy listed, the smoke run passes:** `builtins ok matters.rkt (6 registered), tags.rkt (2
   registered), main.rkt (1 registered); ... a reload loaded both again` (the toy's one command comes from its
   sibling). After the reload the toy registered again, so the sibling was instantiated afresh, not kept as an app
   instance: `namespace-attach-module-declaration` of `main.rkt` attaches its siblings' declarations too, so the
   resolver wrapper finds them declared and does not attach the app's instance. No change to the wrapper is needed;
   the smoke check gains a folder extension (`smoke.rkt` is not mine: the test list's built-in will do once MD-1's
   folder exists; until then `ext-loader-test` covers the checkout, and I rerun the bundle by hand).

## 7. Found reading the code

1. **Five tests reach an extension's exports through `(eval-namespace)`** (`matters`, `lib-linked-tags`,
   `markdown-api`, `extension-transactions`, `text-api`: `(parameterize ([current-namespace (eval-namespace)])
   (dynamic-require file name))`). With the extensions no longer in `eval-namespace` (Run Selection's), that would
   load a second instance. They change to `(extension-ref name sym)` from the new test helper: one line each.
   **Lead:** may I edit those five lines (outside my Owns)?
2. **`eval-namespace` stays Run Selection's** namespace, made as today; `load-init!` still resets it.
3. **The test helper**, `tests/builtin-extensions.rkt`: `(with-builtin-extensions '(matters tags) body ...)` loads
   those built-ins through `load-builtin-extensions! #:only`, runs the body, unloads them after (dynamic-wind), and
   `(extension-ref 'matters 'note-title)` reads an export from the extension's own namespace. A test never also
   requires the module by path.
4. **Instance identity** (item 8): in `ext-loader-test`, an extension built from a string in the person's `ext/`
   returns a `decoration-set` built through `rackmac/text-api`; the core's `decoration-set?` (`rackmac-text`) accepts
   it, and `rackmac/text-api`'s module instance in the extensions' namespace is `eq?` to the app's (compare a
   variable reference's namespace registry through `module->namespace`, or an exported mutable value).

## 8. Tests and done

`tests/ext-loader-test.rkt` (new): a folder extension of two files loads (a person's, from a temp `<config>/ext/`);
a file requiring another extension is refused by the lint (`edge-rule`) and by the loader; unload removes its
commands, keys, kinds and hooks, stops its thread and (via `register-undo!`) its timer, and reload restores them; a
failing built-in (a broken one added to the list by a test parameter) is recorded and runs the hook; the launch hook
runs once through `launch-documents! #:launch-hook? #t`; the built-in list read at compile time equals the one on
disk; instance identity. Then `matters`, `lang`, `launch-extensions`, `extension-api`, `layers`, the four lints,
`command-prompt-lint`, and the bundle smoke run (with a folder extension). The baseline (item 7): `load-builtin-extensions!`
for Matters and Tags timed in fresh processes, median of 20, plus KEYSTROKE-AB's `launch` mode A/B against the base,
written in the As-built note.

**Commits**, one per item as the brief lists, in its order.

## 9. Tiers and capabilities for third-party extensions (A6, #656; owner 2026-12-20 and 2026-12-21)

**Who is third-party.** Anything the loader loads without `#:builtin? #t`: the person's `ext/`, `init.rkt`, a file
given to `load-extension!`. Built-ins (`rackmac/ext/`, and the tests' stand-in for it) are trusted.

**Tiers (decisions §15).** A third-party extension may require the stable doors listed in `rackmac/doors.rkt`
(`rackmac/api`, `services-api`, `text-api`, `buffer-api`, `#lang rackmac`) and another extension's `api.rkt`. An
internal core module or a sibling library fails the load, and the Activity log names it. What a door or a built-in
requires in turn is not checked: only the extension's own code is held to the doors.

**Capabilities.** A third-party extension declares what it reaches outside Rackmac in a `capabilities` submodule of its
main file. The loader reads it as data (nothing of the extension runs first):

```racket
(module capabilities racket/base
  (provide files network programs)
  (define files '("~/Documents/Invoices" (write "~/Documents/Invoices/out")))  ; a folder or file: read; (write …)
  (define network '("api.example.com" "*.example.org"))                       ; client connections to these hosts
  (define programs '("git")))                                                 ; a name on PATH, or a full path
```

Its load, and every call made as it (`call-as-extension`: its commands, hooks and wraps; threads it starts inherit
it), runs under a Racket security guard (`rackmac/capabilities.rkt`). Without declaring anything it may read Racket's
installation and Rackmac's code, read and write its own folder, the temporary folder and Rackmac's config folder, and
open documents the person has open. Everything else is refused with a message that names the extension and the file,
program or host. The person grants more with **Grant Extension Permission…** (Extensions), which lists the recent
refusals; grants are kept in `<config>/extension-grants.rktd`, which a third-party extension can neither read nor
write, and apply from the next load (the command reloads the extensions).

Not covered yet (tech-debt, #825): callbacks an extension schedules through the host's timers run outside
`call-as-extension`, so outside its guard; FFI libraries are not limited; grants have a command, not yet a page in
Settings (that page comes with Rally's Settings).
