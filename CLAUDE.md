# Rackmac

Read docs/DEVELOPMENT.md for the rules, the tests and the workflow.

Before reading files to learn the structure, ask the tools (docs/DEVELOPMENT.md, "Finding your way in the code"):

- `racket tools/module-map.rkt map --brief [PREFIX]`: one line per module, the overview to read first.
- `racket tools/module-map.rkt deps FILE`: what one module provides and requires, its layer, and who requires it.
- `racket tools/module-map.rkt impact FILE` before changing a module; `who-uses NAME` before renaming or moving a binding.
- The LSP tool (racket-langserver) for go-to-definition, references and hover in `.rkt` files.
- `racket -l- resyntax/cli analyze --file FILE` (one file per run, 2-3 min each) for refactoring suggestions on the modules you changed; apply them by hand, one at a time.
- Do not run `raco fmt` on existing modules: its style is not this code base's.
