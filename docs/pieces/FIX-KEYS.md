# FIX-KEYS (as built, 2026-12-19)

Three known bugs left by CONTEXT and REGIONS, and GitHub #569.

1. **A key in a Word or table tab could edit the wrong tab.** `docx-view.rkt`'s and `table-view.rkt`'s
   `key-down!` queued `run-command/safe` directly, so a key queued for tab A ran against whichever tab had the
   focus when the callback ran. They now queue `(send tab run-key-command name k)` (`buffer.rkt`), as the text
   engine's `route-key` does: the command runs under `call-with-command-context` for the tab that got the key,
   with its `#:when` check (#398). Tests: "a key queued for one Word tab runs there after the focus moves to
   another" (`docx-view-test`) and the table twin (`table-grid-test`). Both fail without the change.
2. **The Keyboard Shortcuts dialog did not list keys a text region binds.** `buffer.rkt` now gives
   `region-keymap-entries`, `region-label` and `set-region-label!`; `cheatsheet.rkt`'s `region-shortcut-rows`
   turns them into rows; `ui/palette.rkt` appends them to the dialog under where they apply. `md-lists.rkt`
   labels its region "In a list", so Tab, Shift+Tab and Enter show as "In a list" rows. A region with no label
   reads "In <its name>". `shortcuts-markdown` (the README table) is unchanged: it stays the always-on keys.
   Test: `md-lists-test`, "the list's Tab, Shift-Tab and Enter are listed as keys that apply \"In a list\"".
   **Not done:** `commands.rkt`'s Shortcuts as Text reads only the global keymap (another piece owns that file),
   and the shortcuts file (`shortcuts.rkt`) has no entry form for a region key, so the person's own file cannot
   hold one yet.
3. **#569: CI compiled neither `rackmac/ext` nor `rackmac/text-engine`.** `COMPILE_GLOBS` (the build job and every
   shard) is now `rackmac/*.rkt rackmac/*/*.rkt rackmac/*/*/*.rkt` plus `tests`, `main.rkt` and `tools`, so
   `app.rkt`, the extensions, the engine, `settings/`, `keymap/` and `toolbar/` compile, and a new folder is
   covered without editing the list. The Linux job's extra list went (it is the same globs plus the libraries).

Stale comments: `md-tables.rkt` (the `md-lists.rkt` require and the header) now says the list's keys are a
list-item region's. `docs/EXTENSION-API-BACKLOG.md:87` is about the click and hover slots, and holds no old
key wiring on this base; nothing there changed.

## #574 (flaky macOS CI checks)
- `text-engine-spell-test` "the GUI thread never waited N ms": a fixed 100 ms wall-time budget on a shared runner.
  It now uses `tests/timing.rkt`'s `budget` (5x under `CI`); a real stall (the worker holding the GUI thread) still fails.
- `code-engine-test`'s two 20 ms keystroke medians (the issue's comment: 19-24 ms under load) use `budget` too.
- `docx-view-edit-test` "Return undone alone": not reproduced (6 runs at load 8-14). The check was a regexp
  counting newlines, which also fails for any other cause; it now pumps before the undo and compares the text
  with what it was before Return. If it still flakes on CI it will name the real difference.
