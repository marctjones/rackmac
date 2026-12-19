# Rackmac

Read docs/DEVELOPMENT.md for the rules, the tests and the workflow.

Before reading files to learn the structure, ask the tools (docs/DEVELOPMENT.md, "Finding your way in the code"):

- `racket tools/module-map.rkt map --brief [PREFIX]`: one line per module, the overview to read first.
- `racket tools/module-map.rkt deps FILE`: what one module provides and requires, its layer, and who requires it.
- `racket tools/module-map.rkt impact FILE` before changing a module; `who-uses NAME` before renaming or moving a binding.
- The LSP tool (racket-langserver) for go-to-definition, references and hover in `.rkt` files.
