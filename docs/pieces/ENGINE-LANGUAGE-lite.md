# ENGINE-LANGUAGE-lite: As-built (2026-12-19; branch `claude/wave8-engine-language-lite-c6ce85`, on train `e7b0b9a` + main)

`rackmac/services-api.rkt` now exports, under contracts, `register-engine-language!` (`#:kind`, `#:entered`),
`register-backup-restorer!` and the read `engine-mode-name?`. Each register records an `owner.rkt` undo
(`'engine-language`, `'backup-restorer`) under `current-extension`, so unloading an extension removes its Language and
restorer; outside an extension load nothing is recorded (the app's own Languages stay).

- `lang-plain-text.rkt`: `unregister-engine-language!` beside `engine-mode-name?` (lines 1-30 untouched; `text-mode` can't be removed).
- `recovery.rkt`: `unregister-backup-restorer!`, and `backup-restorer-registered?` (a read for tests).
- `lang-code-engine.rkt`: `adopt!` uses the services-api wrappers; its hand-written `code-languages` undo is gone.
  `code-engine-language?` is now `(and (hash-ref code-languages name #f) (engine-mode-name? name))`, so a stale table
  entry for an unloaded Language is inert (the claimer uses it too).
- Test: `services-api-test` "an extension registers a Language and a backup restorer; unload removes both".
- Not done (not in the brief): `register-tab-engine!` (editor.rkt) has no undo, so an unloaded Language's tab-engine entry
  remains; wave 9's tab-engine registry should take it.
- Results: services-api, lang, recovery, recovery-engine, code-engine, extension-api, the four lints and
  command-prompt-lint all pass, no LOG. R2/R3 unchanged (layer and api-contract lints pass).
- Note: `docs/pieces/TEXT-API.md` does not exist on this base (TEXT-API's note is `docs/TEXT-API-DESIGN.md`); its code is there.
