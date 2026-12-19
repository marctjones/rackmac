# FIX-DOCLING — as built (2026-12-19)

Fixes GitHub #578 and #579 (Docling page, after F5).

## #578 superscript and subscript off the baseline
- `text-engine/view-kinds.rkt`: `shifted-style`, a `text-style` substruct with a `shift` (fraction of the run's
  own font height; `super-shift` 0.5, `sub-shift` -0.25). `text-style-merge` keeps it. `style-font` records the
  shift of the fonts it makes (`font-shift`, weak table), so the layout needs no new seg field.
- `text-engine/layout.rkt`: `lay-font-metrics` measures a shifted font with its shift (ascent grows by it, a
  lowered one's descent grows), so `seg-ascent` draws the run above or below the baseline and `make-row`'s band
  holds it. `view.rkt` is untouched (it already draws at `row-base - seg-ascent`).
- `docling-page.rkt`: `roles-style` turns the `docling-super`/`docling-sub` roles into a `shifted-style`
  (size stays the style sheet's `script` 0.75).
- Test: `tests/docling-script-test.rkt` (laid-out seg rise above/below the baseline, row band, merge).

## #579 open pages restyle with the style sheet
- `docling-page.rkt`: the `'document-styles-changed` hook clears the role cache, then (live-docs.rkt) sends
  every open page a `page-effect` `(restyle)`: `update` derives all decorations again, same units. Not an edit:
  no text change, no undo step (no add-to-history annotation, which would reset the snapshots).
- Test: `tests/doc-style-test.rkt` "an open Docling page's heading follows the style sheet, with no edit";
  it failed before the fix.

## Ran
docling-script, doc-style, text-engine-f0-view, docling-render, docling-view, docling-format-edit tests; layer,
platform, textpct, api-contract and command-prompt lints: all pass. Not driven in the GUI.
