# Third-party notices

Rackmac is MIT licensed ([LICENSE](LICENSE)). It includes the following material of others, each under its own licence.

## In the application

`tools/package/main.rkt` puts the licence texts named here into the application, in the folder `licenses` beside Rackmac's files.

### Rally

The toolkit Rackmac is drawn with. MIT, Copyright (c) 2026 Marc Jones. What Rally includes, among it colours of Avalonia's Fluent theme, Microsoft's Fluent UI System Icons and the
font Inter, is in its own notices: `licenses/rally/THIRD-PARTY-NOTICES.md` in the application, `rally/THIRD-PARTY-NOTICES.md` here. <https://github.com/marctjones/rally>

Its native libraries hold code of others too, and the folder of each has the text of every Rust crate linked into it, of Rust's standard library, and a `README.txt` that lists them:

- **librally_skia:** Skia (BSD-3-Clause, Google and others) through rust-skia (MIT), with Expat, HarfBuzz, ICU, libjpeg-turbo, libpng, Wuffs and zlib. The texts are in `licenses/rally-skia`.
  This software is based in part on the work of the Independent JPEG Group.
- **librally_accesskit,** on Linux and Windows only: AccessKit (MIT or Apache-2.0, with parts of Chromium under BSD-3-Clause). The texts are in `licenses/rally-accesskit`.
- **rally_sandbox**, a program, on Linux and Windows only: Rally's own, MIT, with the Rust crates libc and windows-sys (MIT or Apache-2.0). The text is in `licenses/rally-sandbox`.

### Racket

The runtime and its libraries, version 9.3. MIT or Apache-2.0, with Chez Scheme under Apache-2.0 and smaller parts under other licences, which `licenses/racket/LICENSE.txt` lists.
<https://racket-lang.org>

### OpenSSL

Only where Racket comes with it (macOS and Windows): libssl and libcrypto, version 3. Apache-2.0, the text in `licenses/racket/LICENSE-APACHE.txt`. The OpenSSL Project
Authors. <https://www.openssl.org>

### The names of HTML's characters

`rackmac-markdown/entities.rktd` is the table `entities.json` of the HTML Living Standard, written as Racket data and otherwise unchanged. Copyright (c) WHATWG (Apple, Google, Mozilla, Microsoft).
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). <https://html.spec.whatwg.org/entities.json>

### How Racket's names are used

`rackmac-shell/names/racket.rktd` has the names that Racket's usual libraries export, and for each the lines of Racket's documentation that say how it is used. It is made by `tools/racket-names.rkt`.
Copyright (c) the Racket documentation's authors. MIT or Apache-2.0, like Racket. <https://docs.racket-lang.org>

### Fonts that stand in for Office's

In `rackmac-elements/fonts`, unmodified, each family in a folder with its licence, and used only where the font that a document names is missing. SIL Open Font License 1.1.

- **Carlito:** Copyright 2013 The Carlito Project Authors, with Reserved Font Name "Carlito". The text is in `carlito/OFL.txt`. <https://github.com/googlefonts/carlito>
- **Caladea:** Copyright 2012 The Caladea Project Authors. The text is in `caladea/OFL.txt`. <https://github.com/huertatipografica/Caladea>
- **Liberation Sans, Serif and Mono 2.1.5:** Digitized data copyright (c) 2010 Google Corporation, with Reserved Font Arimo, Tinos and Cousine. Copyright (c) 2012 Red Hat, Inc., with
  Reserved Font Name Liberation. The text is in `liberation/LICENSE`. <https://github.com/liberationfonts/liberation-fonts>

## In the repository only

These are not in the application.

- `rackmac-markdown/tests/spec/spec-0.31.2.json`: the examples of the CommonMark specification, Copyright (C) 2014-16 John MacFarlane, CC BY-SA 4.0. That folder's `LICENSE.md` says what else it holds.
- `tests/data/docling/*.json`: ten sample documents of docling-project/docling, MIT, © The Docling Contributors. The licence is in `tests/data/docling/LICENSE.docling`.
- `rackmac/ui/workbench-icons.rktd`: icons of the Skeptical Engineering Workbench set (`skepticalengineering-design`), used by the old core.
