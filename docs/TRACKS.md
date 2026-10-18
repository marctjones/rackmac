# Parallel tracks: status board

_Updated 2026-10-17 by the lead session. Read this first in any session that continues a track. Each track's design
doc has the detail in its "Status and next steps" section; this page says where everything is, what waits on the
owner, and how the sessions work together._

## How the tracks work

- **One set of shared rules:** DESIGN.md §1, "Shared foundations" (approved by the owner on 2026-10-17): one owner
  per document, the bytes-first codec, the names `document<%>` and `text-projection<%>`, one anchor, one patch
  library, one annotation model and Comments panel, one strike painter, and who owns which shared file.
- **Branches.** Each track works on its own branch cut from `main`. The lead session merges a track into `main` as a
  merge commit, after a combined test run, and only with the owner's go-ahead; each track then merges `main` back.
  Nothing is pushed unless the owner says so.
- **Compile before testing,** with CI's line (`.github/workflows/test.yml`, the Compile step), then run
  `raco test tests`, `raco test rackmac-markdown`, `raco test rackmac-lens` and `raco test rackmac-docx`. Stale
  compiled files fail with "instantiate-linklet: mismatch"; missing ones trip the extension guard (Known issues).
  In a checkout that already has compiled files, also compile the libraries, which CI's line does not cover:
  `raco make rackmac-markdown/*.rkt rackmac-markdown/tests/*.rkt rackmac-lens/*.rkt rackmac-docx/*.rkt`.
- **On `main` after the 2026-10-17 merges** (`d7e63d3`), compiled: the app suite 1,206 tests, rackmac-markdown 158,
  rackmac-lens 5, rackmac-docx 103, no failures.
- **Owner decisions** are quoted when they are relayed between sessions. Only the owner edits DESIGN.md §1 and
  docs/PRODUCT.md.
- **Reviews.** Before a large merge, one read-only review of all the plans together (done on 2026-10-17 with Fable:
  it produced the Shared foundations).

## Where each track stands

| Track | What | Plan (status section) | On `main` | Next, in order | Waits on the owner |
|---|---|---|---|---|---|
| 0 | Shared foundations: codec and sniffing, recovery through the codec, `document<%>`, anchors, read-only with a reason, one strike painter, `author-name` | DESIGN.md §1; DOCLING-MODE-DESIGN.md §10.4 | `28d2e4b` (684262e, 900c303); `56a8a58` (e67ec8f) | Windows-1252 decoding, once Track 4 is approved | Windows-1252 |
| 1 | `.docx` editor | RICH-DOCUMENTS-DESIGN.md, "Status and next steps (2026-10-17)" | `09534c5` (cfe7471): the `rackmac-docx` core, 103 tests; the view spike, GO | `rd-surface` with `rd-view-read` (L), `rd-open` (M), `rd-comments-pane` (M), the read-side UI rows, then editing | item 8; keyboard checks; checks that need Word |
| 2 | Docling editor | DOCLING-MODE-DESIGN.md §10 | `56a8a58` (79f5ea1): the read-only viewer | `dl-sync` (L), `dl-format` (M), `dl-oracle` (S), `dl-comments-view` (M), `dl-outline-source` (S), then Phase 3 | item 8, for `dl-comments-edit` |
| 3 | Text-first surfaces, panels, small languages | TEXT-FIRST-SURFACES-DESIGN.md §13 | `de558ad`, `e20719d` (ca9f8f4) | `tfs-panels` (rest), `tfs-read-only-note`, `tfs-activity-log`, `tfs-keymap-lang`, then §11's later list | library/sidebar.rkt; Show Definition's audience; the panel API's stability |
| 4 | Tabular (CSV, TSV) editor | TABULAR-MODE-DESIGN.md, "Status and next steps (2026-10-17)" | `d7e63d3` (6844ae7): design only | `tab-spike-grid` (L) with `tab-corpus` (S), then `tab-model` | approval of the design; Windows-1252; its ownership rows |

Also on `main` from 2026-10-17: `db866ab` (Shared foundations) and `cf07c97` (the Pollen tests no longer open a real
dialog; the server question says "not in your Library" only when that is true).

## Waiting on the owner

1. **Comments and tracked changes in files** (`docs/PRODUCT.md:83`, Shared foundations item 8). DESIGN.md §1 item 8
   proposes one wording. It gates `rd-ops` (Track 1) and `dl-comments-edit` (Track 2).
2. **Track 4's design,** with the ownership rows it proposes for DESIGN.md §1.
3. **Windows-1252** instead of Latin-1 for non-UTF-8 files with bytes 0x80–0x9F (Track 4's request, Track 0's code).
4. **Track 3's three:** rackmac/library/sidebar.rkt; Show Definition for everyone or behind a setting; the panel API
   at API version 1 or marked experimental.
5. **Checks at the keyboard** (Track 1): input methods, dictation, autocorrect and smart quotes in the `.docx` view;
   ⌘S and ⌘W reaching the menus while it has focus. Checks that need Word, which the development Mac lacks.
6. **DESIGN.md:877 and §14.1** still describe surfaces "built on the same buffer/panel machinery", against §1.

Proposed sessions not yet started: fixing the extension guard on an uncompiled checkout. A Pollen page preview like
Scribble's is now a proposal in docs/PUBLISHING-DESIGN.md ("Pollen page preview"), with one owner decision (remembered
trust per project) and a follow-up fix (Start Pollen Server is open to the local network).

## Known issues

- **Uncompiled checkout.** Run before `raco make`, 12 tests fail (tests/lang-test.rkt, settings-test.rkt:124,
  smoke-test.rkt:49): the extension guard refuses Rackmac's own language modules when they are compiled on demand
  ("extensions may only use rackmac/api, not the private core module version.rkt"). CI compiles first, so CI passes.
- **racket/gui startup crash,** intermittent, only in multi-file `raco test` runs (TEXT-FIRST-SURFACES-DESIGN §13.5).
- **Pollen** is installed on the development Mac since 2026-10-17 (`raco pkg install --auto pollen`). Rackmac's
  Pollen support was checked end to end with it: detection in process and through `racket`, the Language, Start
  Pollen Server, the address read from Pollen's output, the rendered page, and Stop. CI does not install Pollen; its
  tests use stand-ins.

## Continuing a track in a new session

Start one fresh session per track from `main`, briefed with this page, the track's status section and DESIGN.md §1.
Write the status section before a session passes about half of its context, then hand off; a long transcript costs
on every turn, a status section only once.

| Session | Model | Effort | Why |
|---|---|---|---|
| Lead: coordination, merges, verification | Opus 5.5 | high | judgment about merges and relayed decisions; a session can start others only at its own effort or lower |
| Track 1, `.docx` | Opus 5.5 | high | a Cocoa view through the FFI, and `document<%>` across the app's busiest files |
| Track 2, Docling | Sonnet 5.5 | high | well-specified items with property tests; move to Opus if `dl-sync`'s laws will not hold |
| Track 3, text-first | Opus 5.5 | medium | Racket macros and a settings file that people edit |
| Track 4, tabular | Sonnet 5.5 | high | a measured spike against a written plan |
| Cross-plan review | Fable 5.1 | default | read-only coherence check before a large merge |
