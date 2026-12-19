# SERVICES: As-built (2026-12-19; branch `claude/wave9-services-066c0e`, on TEXT-API's `3d0bd36`)

`rackmac/services-api.rkt` exports 38 names at its own provide; no source module is edited. 31 are functions under
`contract-out`: `mac?`, `windows?`, `config-dir`, `report-error!`, `run-command/safe`, `mode-chain`,
`mode-display-name`, `find-mode`, `mode-for-path`, `decode-file`, `decode-text`, `encode-text`, `safe-write-bytes!`,
`find-buffer-by-path`, `no-document-open?`, `current-document`, `visible-buffers`, `messages-buffer?`,
`placeholder-buffer?`, `reload-buffer!`, `buffer-text`, `store-ref`, `store-set!`, `make-extension`,
`unload-extension!`, `register-undo!`, and MD-2's read-only kind predicates from `document-kind.rkt` (hard-parts §3.4:
`md-format`, `md-fold`, `md-view-commands` and the other feature modules use these): `document-open?`,
`editable-document?`, `markdown-note?`, `docx-document?`, `table-document?`. Four are bare struct names (`mode?`,
`mode-name`, `extension?`, `extension-name`); three are parameters named as values in the lint (`current-platform`,
`current-extension`, `large-file-threshold`).

**Left out:** `edit`, `apply-edits`, `map-position` (rackmac/markdown-api exports them; both together would clash);
the shell's setters (`error-reporter`, `add-hook!`, `register-mode!`/`define-mode`, `declare-extension!`, the
`extension` constructor); the other `document-kind.rkt` predicates no Markdown feature uses (`docling-page?`,
`code-language?`, `text-document?`, ...). `report-error!`, `find-buffer-by-path`, the store and `safe-write-bytes!`
are used by `ext/` and the shell, not the feature modules BACKLOG scans, so the list is the brief's, not BACKLOG's re-run.

`eval.rkt` (public and attached lists, one entry per line), `tools/layers.rkt` and the lint (a fourth target, three
parameter values with reasons) take one entry each; README has a paragraph. R1 51, R2 15, R3 58 unchanged.
markdown-api and text-api already clash with each other (`text?`); the test checks services-api against each of
api, markdown-api and text-api separately.

**Not checked:** no GUI driven; no `raco exe` bundle run of the attach; no full sweep.
