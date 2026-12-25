# Rackmac

A text editor for office workers that can be changed while it runs, written in Racket on the toolkit [Rally](https://github.com/marctjones/rally). Notes are plain Markdown files. Every command, and most of
what Rackmac itself does, is made of parts that a person can add to or replace. It is made for macOS, Windows and Linux alike; today it is built and tried on macOS, in a Linux virtual machine, and not on Windows.

It is pre-release software. [docs/PRODUCT.md](docs/PRODUCT.md) says who it is for and has the rules for what people see.

## Run

From the repository, on your own settings:

    racket rackmac-shell/main.rkt

A file may follow, and `--safe` before it starts Rackmac with only its own parts. This is a notes editor: Markdown as source or
formatted, in tabs with a folder panel; Find, undo, saving and recovery after a crash; Find a Command, which has every command; and commands and
parts of your own, approved and loaded while it runs.

Once after cloning, and again after a pull that moves `rally/`, get and build what it needs (Racket 9.3 and Rust's `cargo`):

    git submodule update --init
    cargo build --release --locked --manifest-path rally/native/rally-skia/Cargo.toml
    raco make rackmac-shell/main.rkt rally/rally/private/drawing/skia/backend.rkt

When a part keeps Rackmac from starting properly, it comes up in safe mode by itself, at the latest at the third start. There the Parts window
turns the part off. Stop (Cmd+. on a Mac) ends a command that does not end.

## Make it do something new

**Tools > New Command…** writes a small program that works at once and opens it in a tab; **Tools > Load This Part** puts your change in place while Rackmac runs. The guide goes from that first command to
kinds of file, work that takes a while, and replacing one of Rackmac's own parts:

    racket -S . -l- raco scribble ++main-xref-in --dest ../rackmac-guide docs/guide/{parts,rackmac,reference,outline}.scrbl

Then open `../rackmac-guide/parts.html`. `rackmac.html` beside it is the guide to working on Rackmac itself, with the rules in [docs/DEVELOPMENT.md](docs/DEVELOPMENT.md).

## What is in the repository

| Folder | |
|---|---|
| `rackmac-shell` | The program with the window |
| `rackmac-parts` | The parts that come with Rackmac |
| `rackmac-elements` | What parts draw with |
| `rackmac-kernel` | Names, commands, grants, loading parts, Stop |
| `rally` | The toolkit, a repository of its own |
| `rackmac-markdown`, `rackmac-docx`, `rackmac-sheets`, `rackmac-pptx`, `rackmac-odf`, `rackmac-compound`, `rackmac-old-office`, `rackmac-iwork`, `rackmac-docling`, `rackmac-mail`, `rackmac-svg`, `rackmac-flow`, `rackmac-slides`, `rackmac-mdslides`, `rackmac-lens` | File formats, for any Racket program |
| `docs` | The guides, the design and Marc's decisions |

The old core (`rackmac`, `main.rkt`, most of `tests` and `tools`) is frozen and does not compile here. It runs from the tag `old-core`, whose README describes it:

    git worktree add ../rackmac-old old-core

## Third-party material

- `rackmac-markdown/tests/spec/spec-0.31.2.json`: the CommonMark specification's examples (0.31.2), used only as
  test data; CC BY-SA 4.0, attributed in `rackmac-markdown/tests/spec/LICENSE.md`.
- `rackmac-markdown/entities.rktd`: the WHATWG HTML named-character-reference table (`entities.json`), reformatted;
  the WHATWG HTML Living Standard is licensed CC BY 4.0.
- `rackmac/ui/workbench-icons.rktd`: icons from the Skeptical Engineering Workbench set
  (`skepticalengineering-design`, vendored by `tools/workbench-icons.rkt`).
- IBM Plex is used when installed and is not bundled (#330); if it is bundled, its SIL OFL 1.1 license files ship with it.
- `tests/data/docling/*.json`: ten sample documents from docling-project/docling's test data, used only as test
  data; MIT, © The Docling Contributors, license in `tests/data/docling/LICENSE.docling`.
