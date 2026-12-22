# Rackmac

Rackmac is a text editor for office workers and programmers, written in Racket on the Rally toolkit
(the `rally/` submodule, pinned).

**Parked until Rally is stable.** No new work here unless Marc asks for it. The old core is frozen:
only fixes that unblock its tests (docs/DEVELOPMENT.md, "The old core is frozen").

- Product and rules: `docs/PRODUCT.md` and `docs/DEVELOPMENT.md`. The new core: `docs/ARCHITECTURE.md`, `docs/KERNEL.md`.
- Finding your way: `racket tools/module-map.rkt map --brief [PREFIX]`, then `deps FILE`, `impact FILE` and
  `who-uses NAME`; the LSP tool (racket-langserver) for definitions and references.
- Racket 9.3 is installed. Never build or install Racket.

## Build and test only what changed

- `nice raco make -j 2 <the files you changed>`
- When it compiles, merge it into `develop` and push, without running tests first. Tests never hold up a merge.
- While writing code, running the one test file for that piece (`raco test tests/<file>.rkt`) is fine if it's quick; never `racket tests/<file>.rkt`,
  which exits 0 on failure. Anything more
  only when Marc asks, or for a merge to `main` or a release on his word.
- A test that reads a setting or makes temporary files requires `tests/isolated-home.rkt` right after `no-front.rkt`.
- Don't build or test while an Excise performance test is running.

## Never

- Open pull requests, or wait for or start GitHub CI.
- Launch the app, open windows, send keystrokes or take screenshots on Marc's Mac, unless he asks.
- Run `raco fmt` on existing modules: its style is not this code base's.
