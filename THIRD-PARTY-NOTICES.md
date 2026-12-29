# Third-party notices

Rackmac is MIT licensed ([LICENSE](LICENSE)). It includes the following material of others, each under its own licence.

## In the application

The application has the licence texts in two folders:

- `licenses` of the application, where `README.txt` says what is in it: the texts of Rally, of Racket and of the libraries. It is in `Contents/Resources` on macOS, in
  `share/doc/cl.skpt.rackmac` on Linux and beside the program on Windows. Rally's own `raco rally-bundle` makes it.
- `licenses` beside Rackmac's files, called `app/licenses` here: this page and the texts of all else. `tools/package/main.rkt` makes it.

### Rally

The toolkit Rackmac is drawn with. MIT, Copyright (c) 2026 Marc Jones. What Rally includes, among it colours of Avalonia's Fluent theme, Microsoft's Fluent UI System Icons and the
font Inter (its licence is in `licenses/rally/Inter-OFL.txt`), is in its own notices: `licenses/rally/THIRD-PARTY-NOTICES.md` in the application, `rally/THIRD-PARTY-NOTICES.md` here. <https://github.com/marctjones/rally>

Its native libraries hold code of others too, and the folder of each has the text of every Rust crate linked into it, of Rust's standard library, and a `README.txt` that lists them:

- **librally_skia:** Skia (BSD-3-Clause, Google and others) through rust-skia (MIT), with HarfBuzz, ICU, libjpeg-turbo, libpng, Wuffs and zlib, and on Windows Expat. The texts are in `licenses/skia`.
  This software is based in part on the work of the Independent JPEG Group. On macOS Skia also holds the font Spider Symbol (SIL Open Font License 1.1, Google), whose text is
  there too.
- **librally_accesskit,** on Linux and Windows only: AccessKit (MIT or Apache-2.0, with parts of Chromium under BSD-3-Clause). The texts are in `licenses/accesskit`.
- **rally_sandbox**, a program, on Linux and Windows only: Rally's own, MIT, with the Rust crates libc and windows-sys (MIT or Apache-2.0). The text is in `app/licenses/rally-sandbox`.

### Racket

The runtime and its libraries, version 9.3. MIT or Apache-2.0, with Chez Scheme under Apache-2.0 and smaller parts under other licences, which `licenses/racket/LICENSE.txt` lists.
Of Racket's packages, the modules of parser-tools, syntax-color, option-contract and at-exp-lib that Rackmac requires are among those libraries, as source. The licence file of parser-tools names
the LGPL, and the package's own description MIT or Apache-2.0: `licenses/racket` has the texts of all three, and `app/licenses/parser-tools-lib` that file.
<https://racket-lang.org>

### Chez Scheme

What Racket's program is built on, version 10.5.0. Apache-2.0, Copyright 1984-2026 Cisco Systems, Inc., the text in `licenses/racket/LICENSE-APACHE.txt`. Its own `NOTICE` is in
`licenses/racket/chez-scheme`, with the texts of what is linked or built into it and is under other licences, which Racket's files don't have:

- **LZ4:** BSD-2-Clause, Copyright (c) 2011-2020, Yann Collet, in `LICENSE.lz4`.
- **The Nanopass Infrastructure:** MIT, Copyright (c) 2000-2015 Dipanwita Sarkar, Andrew W. Keep, R. Kent Dybvig, Oscar Waddell, in `LICENSE.nanopass`.
- **zlib:** Copyright (C) 1995-2022 Jean-loup Gailly and Mark Adler, in `LICENSE.zlib`.
- **DecInt:** two functions made from it, by Case Van Horsen, in `LICENSE.decint`.
- **The Unicode Character Database:** Unicode License V3, Copyright (c) Unicode, Inc., in `LICENSE.unicode`.
- **Code in single files,** by Cadence Research Systems, C. David Boyer, Abdulaziz Ghuloum, Olin Shivers, the CHICKEN Team, Gambit's authors and others, in `NOTICES-IN-FILES.txt`.

<https://cisco.github.io/ChezScheme>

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
The application has the texts in `app/licenses/fonts` too.

- **Carlito:** Copyright 2013 The Carlito Project Authors, with Reserved Font Name "Carlito". The text is in `carlito/OFL.txt`. <https://github.com/googlefonts/carlito>
- **Caladea:** Copyright 2012 The Caladea Project Authors. The text is in `caladea/OFL.txt`. <https://github.com/huertatipografica/Caladea>
- **Liberation Sans, Serif and Mono 2.1.5:** Digitized data copyright (c) 2010 Google Corporation, with Reserved Font Arimo, Tinos and Cousine. Copyright (c) 2012 Red Hat, Inc., with
  Reserved Font Name Liberation. The text is in `liberation/LICENSE`. <https://github.com/liberationfonts/liberation-fonts>

### Excise, which reads PDF files

A program of its own beside Rackmac's files, in `excise-pages`, unchanged from Excise's release 3.36.0. MIT, Copyright (c) 2025-2026 Marc Jones. The full texts of all that is named here are in
`licenses/excise-pages`, with a list of them in `index.json`. <https://github.com/marctjones/excise>

It includes the .NET runtime (MIT, with notices of its own), SkiaSharp and HarfBuzzSharp (MIT) with Skia and HarfBuzz, BouncyCastle (MIT), LibJpeg.NET (BSD), the JBIG2 decoder of Apache PDFBox (Apache-2.0),
CoreJ2K, the conversion of CMYK colours of PDFium (BSD), Adobe's CMap resources and glyph list (BSD), the widths of Adobe's 14 standard fonts (APAFML), and the Liberation fonts (SIL Open Font License 1.1).

- **CoreJ2K**, which reads JPEG 2000 pictures, is not under Rackmac's MIT licence. It is under a BSD licence and the notice of JJ2000, which says: "No license or right to this software module is granted for non
  JPEG 2000 Standard conforming products." Both are in full in `licenses/excise-pages`.
- LibJpeg.NET is based in part on the work of the Independent JPEG Group.
- Portions of this software are copyright © The FreeType Project (www.freetype.org). All rights reserved. This is for Linux and Windows.
- Microsoft's list of notices for SkiaSharp and HarfBuzzSharp is there unchanged. It also names parts that are not in the program, among them "gif" and "libmicrohttpd".

## In the repository only

These are not in the application.

- `rackmac-markdown/tests/spec/spec-0.31.2.json`: the examples of the CommonMark specification, Copyright (C) 2014-16 John MacFarlane, CC BY-SA 4.0. That folder's `LICENSE.md` says what else it holds.
- `tests/data/docling/*.json`: ten sample documents of docling-project/docling, MIT, © The Docling Contributors. The licence is in `tests/data/docling/LICENSE.docling`.
- `rackmac/ui/workbench-icons.rktd`: icons of the Skeptical Engineering Workbench set (`skepticalengineering-design`), used by the old core.
