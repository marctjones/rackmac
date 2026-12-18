# Wave 3 lead hand-off (2026-12-18)

The previous wave 3 lead's state, for the next lead. The briefs, inventory, entry points and decisions are in
PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md, "Wave 3: #584 and G"; TRACKS.md "Start here" has the history.

## Where it stands

- **On `main` (not pushed):** stage 1 (T1 `667d2f6`, #584 `fcd6dac`, T2 `e7d90a2`), the log gate (`99b6679`), the
  generated-tab styling fix (`5ad5e38`, `'document-attached`), two tests corrected for it (`c8706f6`),
  `code-engine-test` made speed-independent (`f963788`), K0 (`6c9820a`, fast-forward), plan and TRACKS (`4be5e1c`).
- **Running, each reporting to the lead:** K (`local_c84c892c…`, Opus, `claude/k-the-cut-1cf095`), E-b
  (`local_c65748e0…`, Sonnet, `claude/eb-md-old-editor-60017c`), E-c (`local_4c9944ab…`, Sonnet,
  `claude/ec-spell-find-marks-289d1f`). Next after them: the trial merge of K + E-b + E-c, one sweep, the owner's
  live check (#577), the owner's yes; then U, R, G9.

## K

- Probe cut `c8d48ba` swept: 137 of 190, 51 FAIL, 2 TIMEOUT. Work list: `K-probe/probe-summary.md` in the notes
  folder (per-file counts by error kind; `document-text` on `buffer%` is 186 of the errors, mostly the Docling tests;
  21 `.md` files opening as the old `markdown-mode` in the Library/recents tests). Logs (scratch, may be cleared):
  `/private/tmp/claude-501/s/687262195395/scratchpad/sweep-probe/`.
- Last reported at `7fbd47c`: `buffer%` is `(class object% …)`, every tab has a document that owns "modified", the
  switch/settings/`new-text%-tab!`/`render-document`/`#:highlighter`/`context-canvas%` gone, binary files show a
  message; only `spell.rkt`'s LOG left (E-c's, now deleted on E-c's branch).
- **Granted out-of-row edits:** `docx-comments.rkt:56` (only that `make-anchor` call), `appearance.rkt:89` (the
  `rehighlight!` loop). **`'text-edited` dropped (option a):** K removes it from `hook-names.rkt`, its listeners in
  `annotations.rkt:200`, `buffer-api.rkt:407` and `:614`, and the docs; E-c removed `spell.rkt`'s and
  `extension-marks.rkt`'s. Reported to the owner as a removed public hook (no answer needed unless the owner objects).
- `spell.rkt` refused to K (E-c's row). K also fixed the hook error reporter's loop (an error logged to the Activity
  log, an engine document, re-ran the failing listener) — note it at review.
- **K reported done at `6083bd4`** (hand-over `K-handover.md` in the notes folder; as-built note in K's plan row):
  `buffer%` has 27 methods and shares only `is-modified?`/`set-modified` with `text%` (G9's lint must allow both);
  #592's `head-snip<%>` gone; item 7 checked. The answers above were sent twice (the first was queued while K was
  busy); K is to make items 2-4 on its branch, run the affected tests, and send the commit. The two LOG senders K
  still sees (`spell.rkt:286` `invalidate-bitmap-cache`, `md-fold.rkt:116` `find-first-snip`) are already gone on
  E-c's `d8f4474` and E-b's `0aa17e1`. Then: review K (independent subagent), build the trial merge K + E-b + E-c,
  one full sweep, then #577.
- **Reported by session `local_369c32a3…` (2026-12-18, not yet checked by this lead):** K ready at `642cf52` (45 test
  files; one failure, `headings-provider-test`, said to be E-c's: `headings.rkt` hands providers the tab, not its
  document; that session asked E-c for the fix). K has not reviewed or been swept at `642cf52` by the lead. Check
  that it includes items 2-4 above and the five Library `.md` tests (lib-linked-tags, lib-search, matters, recents,
  external-change).
- **K's own report after that:** the five Library `.md` tests pass at `642cf52` with no LOG (`buffer-structure` is
  engine-only on K; every `.md` opens in the Markdown engine Language); items 2-4 are in `e05e580`. Not yet reviewed
  or swept by the lead. K now reports to `local_369c32a3…`.

## E-c

- Branch tip `15ed8c9` (12 files, all in its row). Review: nothing serious. **Full sweep alone at `15ed8c9` (load
  15-35): 189 of 190.** The one failure, `lib-linked-tags-test` (2 errors, 4 of 4 alone; passes on `main`), is E-c's
  planned stub `markdown-document-structure` raising, reached through `buffer-api.rkt:695-715`'s `text%` fallback,
  because on `main` a `.md` note in that test still opens as the old `markdown-mode` (K's probe saw the same). It
  depends on K: E-c must not merge without K. K was asked to run lib-linked-tags, lib-search, matters, recents and
  external-change and close that path; the trial merge must pass it.
- **Follow-up done, `d8f4474`:** Replace All on an engine Docling page is refused by the page's guard (heads and
  text unchanged), but Find said "Replaced N occurrences": fixed in `ui/find-bar.rkt` (it says "Replace All is not
  available in this document" when the text did not change), with `tests/find-replace-docling-test.rkt`;
  `headings.rkt`'s trailing space fixed; `extension-marks.rkt` keeps `racket/class` (still used). Lead spot-checked
  the diff. Not yet swept at `d8f4474` (3 files on top of the swept `15ed8c9`): the trial merge covers it. Stubs kept on purpose
  for U: `extension-marks` `text%-*-marks`, `structure.rkt` `text-structure`/`markdown-document-structure`,
  `highlight.rkt` no-ops. Hand-over: `E-c-handover.md` in the notes folder.

- **Reported by `local_369c32a3…` (not checked by this lead):** E-c at `5cf6c7f`: providers keep taking the tab
  (lang-docx's docx and docling headings need it); `headings-provider-test`'s own provider reads through the seam; a
  scratch merge of E-c onto K `642cf52` passed headings-provider, lib-outline, docling-outline, find-replace-docling
  and the spell tests. The `docx-view-test` LOG on K alone (`spell.rkt:232` `last-position` from `'mode-changed`) is
  deleted on E-c's branch: the trial merge must show it gone.

## E-b

- Running; no report to the lead yet. Must keep `md-fold.rkt`'s Collapse/Expand Section commands (`app.rkt` still
  requires it, K0's deviation).

## Unanswered / to arrange

- **#577 live check:** before K merges, the owner spends 15 minutes in the real app on the trial merge of K + E-b +
  E-c (build it, launch it, ask the owner through the session that relays to them; give a short list: open .md, .txt,
  .rkt, .docx, a Docling PDF, a CSV, a binary file; type, undo, save, Find, spell, comments, Outline, Scratch Pad).
- Nothing else is waiting on the owner or a worker.

## How the lead sweeps

- One sweep at a time, in the detached worktree `/Users/marc/Documents/GitHub/rackmac-sweep-stage0`; never switch it
  while a sweep runs. Trial merges are built there; resolve the plan doc's row conflicts by keeping each piece's row.
- `cd <worktree> && git checkout -q --detach <commit> && raco make -j 4 rackmac-text/*.rkt rackmac/*.rkt
  rackmac/*/*.rkt rackmac/*/*/*.rkt tools/*.rkt tests/*.rkt && racket tools/sweep.rkt --log <dir> tests/*-test.rkt`
  (run in the background; about 15 minutes). The gate fails a file whose log has "send: no such method" (LOG).
- Timing tests (`fileio-test`'s decode bound and the like) fail under load: rerun alone, three times. Note the load
  (`uptime`) with each sweep. `code-engine-test`'s 5 MB check no longer needs a busy machine (`f963788`).
- Pieces run only their affected tests; the lead reviews each branch with an independent subagent before its sweep.

## Notes folder

`/Users/marc/Library/Application Support/Claude/side-session-notes/local_e2774e42-7640-4dd4-82a3-a8eded2715ed/`:
`G-inventory/` (the `text%` inventory scripts and outputs), `fable-textpct-proposal.md`, `K-probe/probe-summary.md`,
the pieces' hand-overs.
