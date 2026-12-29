# Developing Rackmac

Rules for anyone (person or agent) changing this repository. The guide `docs/guide/rackmac.scrbl` says how the code fits together, how to run it and where a change belongs; read it first.

## Product rules

- **What a person sees and presses** follows [PRODUCT.md](PRODUCT.md), "The interface": looks, spacing, icons, menus, shortcuts, words, behaviour. The rules are there and nowhere else.
- **Fully cross-platform.** macOS, Windows and Linux are equal targets (owner, 2026-12-19). What only one system has goes behind one interface in Rally, with a fallback on the others.
  Documents and help name keys as `Mod` (or ⌘/Ctrl) and say "the file manager". An issue that breaks one system is a bug, not later work. Today Rackmac is built and tried on macOS, in a Linux VM
  by Marc, and not on Windows.
- **Pre-release.** Versions are v0.x. Do not create, plan or mention a v1.0. When and where a package is published is Marc's to decide, so no document or issue plans it.

## The old core is gone (owner, 2026-12-26)

`rackmac/`, `main.rkt`, the old tests and the tools that required them were deleted at the cut (#907). The tag `old-core` still has that tree. The format libraries, the kernel, the elements, the parts, the shell and `rally/` stayed. `tests/` now holds the format-library checks and the Docling samples those checks and the Docling tests read.

## Code rules

- Match the surrounding style: short modules, a header comment saying what the module is for, comments only where they explain *why*.
- Data follows [DATA-IDIOMS.md](DATA-IDIOMS.md): immutable values, contracts on what a module provides, state in few places, no classes.
- What can be replaced or added is a registry entry with an owner. Do not keep a list of such things beside the registry.
- A command has a title, one plain sentence of help that ends in a period, and `#:applies` when it does not always make sense. What it needs is in `#:arguments`, so that it never asks by itself.
- **Rally is used through its public modules** (in `rally/rally/`: `main.rkt`, `element.rkt`, `editor.rkt`, `text.rkt`, `draw.rkt`, `describe.rkt`, `test.rkt` and `platform/`). What Rally gets wrong is put right in [its repository](https://github.com/marctjones/rally), and then the
  pin is moved here: `git add rally`, in a commit of its own.
- **A name that Rally adds is not passed on to parts until somebody has looked at it** ([ELEMENTS.md](ELEMENTS.md) §5).
- **The kernel holds documents, names, and Stop**, and requires no window. A part’s code runs as that part, with the grants it was given. A part reads a document and draws its look through those grants. The shell is the window. A feature’s kind, look, and commands live in the part that owns them, and a copy of the part carries that code. Something goes into the kernel only if a part that replaced it could give itself anything, or if a
  person needs it to get back from a mistake.
- **Format libraries stand alone** (#726, #727): any Racket program can use `rackmac-markdown`, `rackmac-docx`, `rackmac-odf`, `rackmac-rtf`, `rackmac-compound`, `rackmac-old-office`, `rackmac-iwork`, `rackmac-docling`, `rackmac-mail`, `rackmac-svg`, `rackmac-code`, `rackmac-llm`, `rackmac-flow`, `rackmac-slides`, `rackmac-mdslides` and `rackmac-lens`. Each requires only what its
  `info.rkt` names, and nothing of the editor. A format joins its model through a lens, whose laws `rackmac-lens/state.rkt` checks.
- No new dependency beyond the standard Racket distribution without asking. `rackcheck` is for tests only.
- Security rules (data files, other programs, documents that run nothing) are in [SECURITY.md](../SECURITY.md), "Rules for anyone changing Rackmac".

## Build

- Once after cloning, and after a pull that moves `rally/`: `git submodule update --init`, then `cargo build --release --locked --manifest-path rally/native/rally-skia/Cargo.toml`. On Linux and Windows the same for `rally-sandbox`, which holds a sandboxed worker there; macOS has its own.
- Compile what you changed: `nice raco make -j 2 <files>`. `raco make rackmac-shell/main.rkt rally/rally/platform/private/files-macos.rkt` compiles the app (`files-unix.rkt` on Linux, `files-windows.rkt` on Windows). Rally loads the second one only when a file, a folder or a link is first handed to the system, so the first does not compile it, and that would then take about 0.3 s longer in every run.
- **A part is not compiled by `raco make`.** The loader does that when Rackmac starts, so a mistake in one shows only then.
- The guides, the reference for parts and the manual of the outline grammar: `racket -S . -l- raco scribble ++main-xref-in --dest DIR docs/guide/{parts,rackmac,reference,outline}.scrbl`, with the app compiled first. The programs in them are files in `docs/guide/parts/`, read when the page is built. The reference's examples run as real parts while it is built, and what they show is what came out.
- The kernel's manual: `racket -S . -l- raco scribble ++main-xref-in --dest DIR rackmac-kernel/scribblings/rackmac-kernel.scrbl`. Compile first, with `raco make rackmac-kernel/main.rkt rackmac-kernel/window.rkt rackmac-kernel/part/*.rkt`. `-S .` finds the packages in the checkout, which need not be linked, and `++main-xref-in` the links to Racket's own manual. The format libraries have manuals in their `scribblings/`.
- `extensions/` has parts that Rackmac does not load by itself, such as `extensions/org/`. A person puts one into their folder of own parts. Each uses only what any part can; its tests are in `extensions/tests/`.
- The application people install: `racket tools/package/main.rkt` makes it in `dist/`, for the system it runs on, and opens nothing. Rackmac's modules and Racket's own libraries go in as compiled files, so a
  part finds the kernel, and any library of Racket's core, as it does from the source. `raco exe` alone does not do: modules in an executable have no files, and no part would load (#939).
- On Linux and Windows making the application also needs Rust's `cargo` and a connection, from which Rally reads the licences of its library for screen readers (rally #343).
- `rackmac-shell/bench/key.rkt` times a key through the whole app without a window. Times are compared with the results before (`studies/redesign/results/`), never with a limit.
- Never start the app, send keystrokes or take pictures of the screen from an automated session, unless Marc asks for it.

## Tests

- **Always run them, without asking** (Marc, 2026-12-24): those of what a change touches, before it is merged. A change comes with its tests.
- **Nothing opens on the person's screen**: no window, and no page, file or folder through the system. `rackmac-shell/tests/isolated.rkt` stands in for the system, and `start-shell!` in `support.rkt` stops a test whose commands would reach the real one.
- One file: `raco test <file>`, never `racket <file>`, which prints a failure and still exits 0. The new core's tests are in each package's `tests/`. `tests/` at the top holds the format-library checks.
- **In a real window, on GitHub's machines only.** `rackmac-shell/tests/real-window/` starts Rackmac in a window of the system, presses keys and clicks as a
  person does, and takes pictures. Anywhere else each of its files says that it was skipped. When Marc asks for tests, push a tag: `try-macos-N`, `try-linux-N`,
  `try-windows-N`, or `try-all-N` for the three; where no tag can be pushed, `.github/workflows/window.yml` says how to start it by hand, and there `mac-app` makes the application for macOS and opens it (`package-test.rkt`). What a person does is a scene in `scenes.rkt`, and `window-test.rkt` plays each in a run of its own. The
  pictures are in the run's files for a day; delete them there once you have them, since that space is shared.
- **Screen readers** (#967): the same workflow with `readers-macos`, `readers-linux` or `readers-windows` starts Rackmac under VoiceOver, Orca or NVDA, presses the keys of `rackmac-shell/tests/screen-readers/steps.rkt`
  in a note, a Word document, a sheet, slides, a PDF file, Settings and a picture, and writes what the reader said after each into the job's log. Somebody reads that: it passes whenever the reader could be started.
  Orca also runs in a container, with one `dbus-run-session` and `xvfb-run` for each; several at once only in process namespaces of their own, since a new Orca ends the others.
  What is said, for who makes something that is drawn: give it a name, make a text that changes `#:live`, and don't do both for what has the keyboard, since a reader says a new name of that by itself.
- **Never on the person's own settings.** A test that reads a setting or makes files requires `rackmac-shell/tests/isolated.rkt` first.
- A test of something in a window uses Rally's host without a screen. Assert what is so, and not how it is drawn.

## Finding your way in the code

Two tools answer "what is where, and who uses it" without reading whole files. Both see the expanded
program, so a `require` a macro adds, `prefix-in`, `rename-in` and uses inside macros are all counted,
which grep misses.

- `tools/module-map.rkt` (reads the module list and layers from `tools/layers.rkt`; prints to standard
  output, or `--out FILE`; nothing is written to the checkout). Compile what you ask about first
  (`raco make rackmac-shell/main.rkt`): a module whose compiled file is stale is compiled in memory on every run, which is slow. It knows the kernel, the format libraries, Rally, the elements, the parts and the shell (`tools/layers.rkt` has the list).
  - `racket tools/module-map.rkt map [PREFIX ...]`: one entry per module, with its layer, size, the first
    sentence of its header comment, what it provides, which checkout modules and libraries it requires,
    and who requires it. `map rackmac-kernel/` maps one directory. The whole map is large (about 300 KB);
    `map --brief` gives one line per module (path, layer, size, header sentence), about 60 KB, the overview
    to read first.
  - `racket tools/module-map.rkt deps FILE`: the same entry for one module.
  - `racket tools/module-map.rkt impact FILE`: every module that requires FILE, directly or not, with its
    layer: what a change to FILE can break, and what a move has to take along.
  - `racket tools/module-map.rkt who-uses NAME [PREFIX ...]`: where NAME is defined and every use by
    import, as `path:line:col`. It expands only the modules that require a provider of NAME (a second or two
    each), so it is the check before a rename or a move.
  - `racket tools/module-map.rkt unused [PREFIX ...]`: requires a module does not use. Run it after a split.
    A module required only for its effects (one that registers commands, say) is listed too: check before
    deleting.
- racket-langserver for Claude Code's LSP tool (go to definition, find references, hover, document
  symbols, rename) on `.rkt` files. The plugin is `.claude/marketplace/racket-lsp/`, enabled in
  `.claude/settings.json`. Each machine needs `raco pkg install racket-langserver` once (a development
  tool, not a dependency of the app), then `claude plugin install racket-lsp@rackmac-tools --scope project`
  if Claude Code does not offer it. A new Claude Code session picks it up.
  - Warm-up: `documentSymbol` answers at once, but definition, hover and references need the file
    analysed first (about 40 to 60 s for a large module on a loaded machine; the first diagnostics for
    the file mark the end). "No definition found" or "No hover information" on a file you just opened
    means "not analysed yet", not "no such symbol": wait and retry. If calls keep timing out, kill the
    `racket -l racket-langserver` process; Claude Code starts a new one on the next call.
  - Scope: references cover only files the server has opened and analysed. For a repo-wide answer use
    `racket tools/module-map.rkt who-uses NAME`.

Two more development tools help write and tidy code. Like racket-langserver they are installed per
machine and are not dependencies of the app: `raco pkg install resyntax fmt`.

- Resyntax suggests refactorings from a library of rules (a `let` that can be `define`s, an old form
  with a newer one, a needless `begin`, and so on), each shown with the code before and after.
  `racket -l- resyntax/cli analyze --file FILE` (or `--directory DIR`) only reports; `fix` with the same
  arguments rewrites the files. Use `analyze` on the modules a change touched, and apply a suggestion only
  where it reads better: never `fix` a whole directory in one commit, since parallel sessions edit the same
  files. It expands each module fully, so it is slow: about 2 to 3 minutes a file (82 to 816 lines) on a
  loaded machine, and a `--directory` run over a package did not finish in 23 minutes. Give it one
  `--file` per changed module, several runs in parallel if need be, never a directory; raise
  `--analyzer-timeout 60000` when it says an analyzer timed out. Its suggestions are style (mostly `let`
  to internal `define`), not bugs, and its rewritten code comes out in fmt's layout, so copy the idea into
  the house layout by hand rather than running `fix`. (Its launcher is not on `PATH`, hence
  `racket -l- resyntax/cli`.)
- fmt (`raco fmt FILE` prints the formatted file; `-i` rewrites it) formats Racket code. Its style is not
  this code base's: it puts each `provide` name and `let` binding on its own line and does not keep
  end-of-line comments aligned, so on an existing module it rewrites most lines (picker.rkt: 337 changed
  diff lines of 283). Use it on a new file before its first commit, if at all; never reformat an existing
  module.

## Commits, issues, releases

- Work on a branch from `develop`, merge it into `develop` and push. `main` moves on Marc's word. No pull requests, and no GitHub CI on a push. The one workflow, `window`, is for the tests in a real window, below “Tests”.
- Small commits: a short first line that names the issues (`(#59, #60)`), a blank line, then what changed and why.
- Close a finished issue with `gh issue close N --repo marctjones/rackmac --reason completed --comment "Done in <sha>."`; comment instead if it is partly done.
- GitHub issues and milestones are the plan and say how far it is. No plan, hand-over note or status page is committed.
- A decision of Marc's goes into [DECISIONS.md](DECISIONS.md). The design is [REDESIGN.md](REDESIGN.md), the architecture in short [ARCHITECTURE.md](ARCHITECTURE.md).
- A release is an annotated tag `v0.N.0` on `main`, with notes, when Marc says so. Before a large change of direction, tag what is there, so that one can go back.
