# Feature moves: Markdown out of the core, then its move (as built)

Plan 4.1's items 8 (part 1), 15 (part 2) and 19 (Markdown's generated move), one session end to end
(decisions §11). Base: `main` `7d299f6`. Three things, not two: the core; the `rackmac-markdown/` library
(the pure parser, no editor), shared through the resolver; and the Markdown extension (the editor feature).
The core requires neither.

## Part 1 (item 8)

| Commit | What |
|---|---|
| `52f2394` | Heading keywords: the configured list lives in a library-level box (`set-heading-keywords!`, `default-heading-keywords`, rackmac-markdown/ast.rkt). `heading-keywords` stays a parameter (default `#f` = the box) so `parameterize` still overrides it. A parameter set by calling it changes only the calling thread's value; the engine's colorers would miss it. |
| `b3c4ef7` | `edit`, `normalize-edits`, `apply-edits`, `map-position` → `rackmac-text/edits.rkt`, contracted there; the Markdown library re-exports the same bindings and lists `rackmac-text` in its deps; `patch.rkt` takes them from rackmac-text. Not in `rackmac-text/main.rkt` (rackmac/api has its own `map-position`): required by path. |
| `e52aead` | `document-headings.rkt` → `rackmac-markdown/headings.rkt`, `md-links.rkt` → `rackmac-markdown/links.rkt` (git mv), each its own module, not in `main.rkt`. Core `headings.rkt` defines its own `doc-heading` (every format's outline entry). |
| `4be2617` | `markdown-structure-provider` → `rackmac/md-structure.rkt` (Markdown's row), registered for `markdown-mode`; the engine's Markdown passes know it by its name `'markdown`; `buffer-api.rkt` and `api.rkt` no longer name it. |

### Rulings and decisions

- **Heading keywords (lead fp3):** the list's home is the library (default TODO/WAITING/DONE). Library owns the
  setting, its sync and its hook (Library 2's lines) and pushes the list in with `set-heading-keywords!`; Markdown
  never requires Library. **With Library left out, custom keywords fall back to the defaults.**
- **Two `doc-heading` structs.** The core's (`headings.rkt`) is what Word, Docling and the structure outline build;
  the library's (`rackmac-markdown/headings.rkt`) keeps the old name and fields so Library's `index-facts.rkt`
  repoints by path alone. Renaming the library's is open (lead).
- **No Markdown headings provider.** Markdown's Outline comes from its structure provider through
  `structure-headings`; the brief's "Markdown registers its headings provider" was out of date, so none is added.
- **The structure provider is not on Markdown's door yet.** `markdown-api.rkt` is core until the move, and
  requiring `md-structure.rkt` from it would be an F2 edge. An extension asks `(structure-provider-for
  'markdown-mode)`, which `rackmac/api` has. A person's code that took `markdown-structure-provider` from
  `rackmac/api` changes (for Closing's README).
- **F1 +1 until the move:** `md-structure.rkt` joins Markdown's row (coordinator's ruling: expected, not red).
  Writing tools' `md-spell-mask.rkt` does the same when Spelling's cut lands.
- **`ext/matters.rkt:14`** (coordinator): keeps requiring `markdown-api.rkt`; the move tool rewrites it to
  `ext/markdown/api.rkt`; Matters is left out together with Markdown (rule 4). Nobody hand-edits it.

### Forwarders (pure re-exports; no lane may require one; each deleted in part 2)

| Old path | Forwards to | For (holder) |
|---|---|---|
| `rackmac/document-headings.rkt` | `rackmac-markdown/headings.rkt` | `library/index-facts.rkt` (Library 2) |
| `rackmac/md-links.rkt` | `rackmac-markdown/links.rkt` | `library/wiki-ui.rkt` (Library 2) |

Both stay on `tools/extension-map.rkt`'s core list until deleted.

### Counts

- F1 81 → 82 (`md-structure.rkt`). F2 1 (unchanged). F8-lines 24833 → 24625. layer-lint R2 8 → 7.
- Core modules requiring `markdown-lib.rkt` (grep, F9 not yet on main): 12 at the base → 9.

### Owed

- One formatted keystroke A/B against `main` (Fable's change 4), at the lead's time.
- A bundle smoke of `b3c4ef7` (`rackmac-markdown` requiring `../rackmac-text/edits.rkt` by relative path: the
  first library-to-library relative require; the bundle installs the packages as siblings).

## Part 2 (item 15)

Waits on Writing tools' Spelling cut and Library 2's repoint of `index.rkt`, `index-facts.rkt`, `wiki-ui.rkt`.

## Markdown's move (item 19)

Waits on part 2, the Loader session's items 3 and 4 on `main`, and this session's `eval.rkt:56, :61` cut.
