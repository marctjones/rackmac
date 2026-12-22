# Rackmac

Rackmac is a text editor for office workers and programmers, written in Racket on the Rally toolkit
(the `rally/` submodule, pinned).

**Parked until Rally is stable.** No new work here unless Marc asks for it. The old core is frozen:
only fixes that unblock its tests (docs/DEVELOPMENT.md, "The old core is frozen").

- Product and rules: `docs/PRODUCT.md` and `docs/DEVELOPMENT.md`. The new core: `docs/ARCHITECTURE.md`, `docs/KERNEL.md`.
- Finding your way: `racket tools/module-map.rkt map --brief [PREFIX]`, then `deps FILE`, `impact FILE` and
  `who-uses NAME`; the LSP tool (racket-langserver) for definitions and references.
- Racket 9.3 is installed. Never build or install Racket.

## Build. Don't test.

- `nice raco make -j 2 <the files you changed>`
- Don't run tests or checks of any kind: no test files, suites, manual test, window checks, benchmarks or timings,
  not even one quick one. This overrides the idiomatic-racket skill where it asks for `raco test` to pass.
- When it compiles, merge into `develop` and push at once, and say that it wasn't tested.
- Tests run only when Marc asks for them in words, or as part of a merge to `main` or a release on his word.
- A test run uses `raco test tests/<file>.rkt`; `racket tests/<file>.rkt` exits 0 on failure.
- A test that reads a setting or makes temporary files requires `tests/isolated-home.rkt` right after `no-front.rkt`.
- Don't build or test while an Excise performance test is running.

## Never

- Open pull requests, or wait for or start GitHub CI.
- Launch the app, open windows, send keystrokes or take screenshots on Marc's Mac, unless he asks.
- Run `raco fmt` on existing modules: its style is not this code base's.
