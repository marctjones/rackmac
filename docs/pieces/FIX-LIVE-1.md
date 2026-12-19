# FIX-LIVE-1: As-built (2026-12-19; branch `claude/fix-live-1-b11510`, on train `e7b0b9a`)

1. **The palette dims what does not apply.** `palette-items` (`commands.rkt`) items gain a sixth field, `applies?`
   (`command-enabled?`), past what `pick-item-fields` searches. `ui/palette.rkt` passes `#:dim?` to the picker for
   both the Command Palette and Explain a Command, and the footer begins "Does not apply here." for such a row.
   Order is unchanged (recents, applicable, the rest): a recent that no longer applies still sits first, now dimmed.
   To draw it, three small edits outside the brief's list: `picker.rkt` (`make-stage`/`pick` take `#:dim?`, a
   predicate on items) and `ui/controls/list.rkt` (`list-control%` `set-dimmed!`/`dimmed-row?`; `draw-list`
   `#:dimmed` draws a row's text in `text-disabled`). Choosing one still runs `run-command/safe`, as before.
   Test: `palette-test.rkt` (items carry `applies?`; the dialog dims Toggle Comment in a note, lights Zoom In, and
   the footer says so).
2. **`raco make main.rkt` builds the app.** `main.rkt` has a `compile-deps` submodule requiring `rackmac/app.rkt`.
   Checked: with `rackmac/compiled/app_rkt.zo` and `rackmac/ext/compiled/` deleted, `raco make main.rkt` brings
   back `app_rkt.zo` and the `.zo` of both built-ins. The built-in extensions (`rackmac/ext/matters.rkt`, `tags.rkt`;
   loaded through runtime paths) are named in `compile-deps` too, until EXT-LOADER's generated list replaces
   that (lead's follow-up); `tests/main-compile-deps-test.rkt` fails when a `rackmac/ext/*.rkt` is not named.
3. Doc lines: REGIONS' As-built (plan §4 row) and `REGION-KEYMAP-DESIGN.md` §7.

**Not checked:** no GUI driven (the dimmed ink is checked by the row's flag, not by pixels).
