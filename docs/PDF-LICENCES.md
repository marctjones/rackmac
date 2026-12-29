# What shipping Excise's PDF program asks of Rackmac

Notes for Marc (#1022), read on 2026-12-25 from the licence folder of Excise's trial program for macOS, `excise-pages-3.31.0-trial1`. They quote and point; where a text leaves a question open, the question is
listed and not answered, until someone does.

**The released program, 3.36.0, was read on 2026-12-29,** for macOS, Windows and Linux. Its folder has a text for each of the 19 packages that its `index.json` names, and Excise's own licence. The notices that were missing in the
trial are there: Wuffs (its copyright line in `index.json`, with the Apache licence), Vulkan Memory Allocator, D3D12 Memory Allocator and SPIRV-Cross. New since the trial is Apache PDFBox's JBIG2 decoder, with its NOTICE and what was
changed. The macOS library still has no FreeType in it. Nothing else asks for more than what section 4 does. `rackmac-shell/tests/real-window/package-test.rkt` looks for the texts in the application.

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

**Marc's answer** (2026-12-25), to the limit and the patent warning as quoted above: "The joeg license notice is fine". It is read as: the decoder ships beside Rackmac's MIT licence, with JJ2000's notice in full, and
Rackmac's notices say that this part is not under MIT and carries the limit. No patent was looked up.

**Not put to Marc:** whether "products claiming conformance to the JPEG 2000 Standard" asks for such a claim. Rackmac's notices claim no conformance.

## 2. The GIF code in Skia's notices

**What it is.** `HarfBuzzSharp.NativeAssets.Linux-Third-party-notices.txt` is Microsoft's list for SkiaSharp and HarfBuzzSharp, and Excise gives it for both libraries on every system. Its section "gif" is the notice
of Mozilla's decoder:

> Version: MPL 1.1/GPL 2.0/LGPL 2.1

> The contents of this file are subject to the Mozilla Public License Version 1.1 (the "License"); you may not use this file except in compliance with the License.

> If you do not delete the provisions above, a recipient may use your version of this file under the terms of any one of the MPL, the GPL or the LGPL.

The folder has the notice only. The text of the MPL 1.1 is not in it, and the notice points to <http://www.mozilla.org/MPL/>. What the MPL asks of whoever ships a compiled program, among it where the source can be had, is in
that text and was not read for these notes.

**Is that code in the program?** Excise looked (2026-12-25) and says no, on all three systems:

- **Read by Excise:** `build.cake` of SkiaSharp at its tag v3.119.4, and `BUILD.gn`, `skia.gni` and `DEPS` of Skia at the commit it names (mono/skia 7dbfc07dd331). Wuffs is on by default, and no other GIF decoder is named.
- **Seen by Excise in the libraries:** the symbols of the Windows and Linux files, for x64 and ARM, show Wuffs.
- **Seen here in the macOS file**, which has no symbols: `#gif: bad palette` and `wuffs_base__image_decoder`, and none of `SkGif`, `Netscape` or `mozilla`. This is the weakest of the checks.
- **Inferred, not proven:** that Microsoft built its packages from that tag with those files, and that the section is left over from an older or fuller build of Skia.

## 3. Found in the same file, and not asked before

Two more sections of that list say something of whoever ships it.

**libmicrohttpd**, the LGPL 2.1 in full:

> Some of this code is DUAL-LICENSED. If you use MHD without HTTPS/SSL support, you are free to choose between the LGPL and the eCos License […]. If you compile MHD with HTTPS support, you must obey the terms of the GNU LGPL.

Excise's answer is the same: it is not compiled in. In Skia's build files it is only for the tool `skiaserve`, inside `if skia_enable_tools`, which SkiaSharp's build sets to false. The symbols for Windows and Linux show nothing
of it, and the macOS file has neither `microhttpd` nor `MHD_` in it. What was inferred for the GIF code is inferred here too.

**FreeType**, the FreeType License or the GPL 2, to choose from:

> If you use it, or only parts of it, in a program, you must acknowledge somewhere in your documentation that you have used the FreeType code. (`credits')

> Portions of this software are copyright © \<year\> The FreeType Project (www.freetype.org). All rights reserved.

The macOS file has no `FreeType` in it and uses the system's CoreText. On Linux, and perhaps on Windows, FreeType is to be expected.

Microsoft's list ships unchanged, with a line in Rackmac's notices on which parts are not in the program (the coordinator's choice, 2026-12-25; easy to change).

**Missing in the trial, and added by Excise for 3.30.0:** the notices of Wuffs (Apache-2.0, copyright 2017 The Wuffs Authors), Vulkan Memory Allocator (MIT; Linux and Windows), D3D12 Memory Allocator (MIT; Windows) and
SPIRV-Cross (Apache-2.0; Windows). So the trial's folder is not the one to ship.

## 4. What Rackmac does about it

- The whole licence folder of the program goes into the application unchanged, as `licenses/excise-pages`. The package cannot be made with the program and without that folder (`tools/package/pdf-program.rkt`).
- `THIRD-PARTY-NOTICES.md` gets a section for the program when it first ships: Excise under MIT, what it includes by name, the credit to the Independent JPEG Group that LibJpeg.NET's text gives, the credit to FreeType where
  the released files have it, and these two lines:

  > **CoreJ2K**, which reads JPEG 2000 pictures, is not under Rackmac's MIT licence. It is under a BSD licence and the notice of JJ2000, which says: "No license or right to this software module is granted for non
  > JPEG 2000 Standard conforming products." Both are in full in `licenses/excise-pages`.

  > Microsoft's list of notices for SkiaSharp and HarfBuzzSharp is there unchanged. It also names parts that are not in the program, among them "gif" and "libmicrohttpd".
