# What shipping Excise's PDF program asks of Rackmac

Notes for Marc (#1022), read on 2026-12-25 from the licence folder of Excise's trial program for macOS, `excise-pages-3.31.0-trial1`. They quote and point; where a text leaves a question open, the question is
listed and not answered. The released program has to be read again, since its folder can differ.

Rackmac ships the program as a file of its own beside its own files, unchanged, starts it as a separate process and talks to it through pipes ([PDF.md](PDF.md)).

## 1. JJ2000, in the JPEG 2000 decoder

**What it is.** Excise decodes JPEG 2000 pictures with CoreJ2K 2.4.2.112, which descends from JJ2000. It comes with two texts: `CoreJ2K-License.txt`, a BSD licence with three conditions, and
`CoreJ2K-Third-party-notices.txt`, the JJ2000 notice of 1999/2000. Excise lists the pair as `LicenseRef-CSJ2K-JJ2000`, "CoreJ2K BSD-3-Clause / JJ2000 restricted-use notice". The package itself declares only
`BSD-3-Clause`.

**The wording that matters**, in the notice:

> JJ2000 Partners […] agree not to assert against ISO/IEC and users of the JPEG 2000 Standard (Users) any of their rights under the copyright, not including other intellectual property rights, for this software
> module with respect to the usage by ISO/IEC and Users of this software module or modifications thereof for use in hardware or software products claiming conformance to the JPEG 2000 Standard.

> Those intending to use this software module in hardware or software products are advised that their use may infringe existing patents.

> No license or right to this software module is granted for non JPEG 2000 Standard conforming products.

> This copyright notice must be included in all copies or derivative works of this software module.

and in CoreJ2K's own licence:

> Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.

**What it plainly asks:** both texts go with every copy of Rackmac that has the program.

**Open questions:**

1. The notice is a promise "not to assert" copyright, to "users of the JPEG 2000 Standard", for "products claiming conformance to the JPEG 2000 Standard". Rackmac and Excise read such pictures and claim nothing in
   so many words. Is that enough, or should the notices say that the decoder conforms to the standard?
2. "No license or right […] for non JPEG 2000 Standard conforming products" limits what others may do with that code. Does that need a sentence beside Rackmac's MIT licence, so that nobody takes the whole application
   for MIT?
3. It names patents and excludes "other intellectual property rights" from the promise. No patent was looked up for these notes.

## 2. The GIF code in Skia's notices

**What it is.** `HarfBuzzSharp.NativeAssets.Linux-Third-party-notices.txt` is Microsoft's list for SkiaSharp and HarfBuzzSharp, and Excise gives it for both libraries on every system. Its section "gif" is the notice
of Mozilla's decoder:

> Version: MPL 1.1/GPL 2.0/LGPL 2.1

> The contents of this file are subject to the Mozilla Public License Version 1.1 (the "License"); you may not use this file except in compliance with the License.

> If you do not delete the provisions above, a recipient may use your version of this file under the terms of any one of the MPL, the GPL or the LGPL.

The folder has the notice only. The text of the MPL 1.1 is not in it, and the notice points to <http://www.mozilla.org/MPL/>. What the MPL asks of whoever ships a compiled program, among it where the source can be had, is in
that text and was not read for these notes.

**Is that code in the program?** Probably not, and this is a sign and no proof. Read out of the macOS file `libSkiaSharp.dylib` (it names itself Skia m119):

- It has the messages and class names of **Wuffs**, another GIF decoder, such as `#gif: bad palette` and `wuffs_base__image_decoder`.
- It has none of `SkGif`, `Netscape` or `mozilla`.

**Open questions:**

4. Can SkiaSharp's makers, or the build files of its version 3.119.4, confirm that Mozilla's GIF code is not compiled in? If it is, the MPL's terms for compiled programs apply.
5. **Wuffs has no notice in Excise's folder**, though it is in the file. Rackmac's own notices name it for Rally's Skia, with its text. Excise should add it.

## 3. Found in the same file, and not asked before

Two more sections of that list say something of whoever ships it.

**libmicrohttpd**, the LGPL 2.1 in full:

> Some of this code is DUAL-LICENSED. If you use MHD without HTTPS/SSL support, you are free to choose between the LGPL and the eCos License […]. If you compile MHD with HTTPS support, you must obey the terms of the GNU LGPL.

The macOS file has neither `microhttpd` nor `MHD_` in it, so it is probably not compiled in. Again a sign and no proof, and the files for Windows and Linux were not looked at.

**FreeType**, the FreeType License or the GPL 2, to choose from:

> If you use it, or only parts of it, in a program, you must acknowledge somewhere in your documentation that you have used the FreeType code. (`credits')

> Portions of this software are copyright © \<year\> The FreeType Project (www.freetype.org). All rights reserved.

The macOS file has no `FreeType` in it and uses the system's CoreText. On Linux, and perhaps on Windows, FreeType is to be expected.

**Open question:**

6. For the libraries in the list that are not in the file, is it right to pass the list on as it is, as Excise does, or better to say beside it which of them are there?

## 4. What Rackmac does about it

- The whole licence folder of the program goes into the application unchanged, as `licenses/excise-pages`. The package cannot be made with the program and without that folder (`tools/package/pdf-program.rkt`).
- `THIRD-PARTY-NOTICES.md` gets a section for the program when it first ships: Excise under MIT, and what it includes by name, with JJ2000's limit in its own words, the credit to the Independent JPEG Group that
  LibJpeg.NET's text gives, and the credit to FreeType.

To ask of Excise: the notice of Wuffs, and the answer to question 4.
