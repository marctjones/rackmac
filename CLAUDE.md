# Rackmac

Rackmac is a text editor for office workers and programmers, written in Racket on the Rally toolkit
(the `rally/` submodule, pinned).

**Focus: Rackmac, on its adopted design (`docs/REDESIGN.md`), MVP first.** Rally has its own project. Rally stays beta, and 1.0 comes only when Marc
says so. Compare speed with earlier results, never with limits.

Work goes on in the new shell, `rackmac-shell/`, over the kernel, `rackmac-kernel/` (docs/DECISIONS.md, entry 18);
file what Rally gets wrong in Rally's repository. The old core, `rackmac/` and `main.rkt`, is frozen and
does not compile on the pinned Rally (docs/DEVELOPMENT.md, "The old core is frozen").

- How the code fits together and where a change belongs: `docs/guide/rackmac.scrbl`. Making a part: `docs/guide/parts.scrbl`.
- What people see and press follows `docs/PRODUCT.md`, "The interface"; the other rules are in `docs/DEVELOPMENT.md`. The architecture in short:
  `docs/ARCHITECTURE.md`; the kernel: `docs/KERNEL.md`.
- Finding your way: the LSP tool (racket-langserver) and `git grep`. For the kernel, the format libraries and Rally, also
  `racket tools/module-map.rkt map --brief [PREFIX]`, `deps FILE`, `impact FILE` and `who-uses NAME`; it does not know the shell, the elements or the parts.
- Racket 9.3 is installed. Never build or install Racket.

## How work is done

- Follow the idiomatic-racket skill. Fix root causes, not symptoms.
- Work on a branch from `develop`, merge it into `develop` and push, all yourself. `develop` moves to `main` only when Marc says so.
- Search the issues before you file one. File one for a bug you leave or a workaround you ship (label `tech-debt`).
- Add no hooks, gates, checking scripts or process rules.

## Build. Don't test.

- `nice raco make -j 2 <the files you changed>`
- Don't run tests or checks of any kind: no test files, suites, manual test or window checks, not even one quick one.
  This overrides the idiomatic-racket skill where it asks for `raco test` to pass.
- Speed measurements are allowed, and comparing them with earlier results, as long as they open no window.
- When it compiles, merge into `develop` and push at once, and say that it wasn't tested.
- Tests run only when Marc asks for them in words, or as part of a merge to `main` or a release on his word.
- A test run uses `raco test tests/<file>.rkt`; `racket tests/<file>.rkt` exits 0 on failure.
- A test that reads a setting or makes temporary files requires `rackmac-shell/tests/isolated.rkt` first (old core: `tests/isolated-home.rkt` right after `no-front.rkt`).
- Don't build or test while an Excise performance test is running.

## Never

- Open pull requests, or wait for or start GitHub CI. The exception is testing Rally and Rackmac on GitHub's machines when Marc asks for tests, never on a push.
- Launch the app, open windows, send keystrokes or take screenshots on Marc's Mac, unless he asks.
- Run `raco fmt` on existing modules: its style is not this code base's.
