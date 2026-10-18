# Publishing (epic E22)

_Decided in conversation 2026-09-27/28. Short on purpose: it records decisions and their reasons, not a spec._

## Goal

Make Rackmac a higher-quality publishing tool, primarily **PDF and slides**, with **visible styles** and a
programmable layer that is **accessible to power users but easier than Pollen**. The Racket-hosted publishing
languages (Scribble, Slideshow, Pollen) become editable Rackmac **Languages** with a live preview.

Note the two senses of "Language": in Rackmac it is a document type (Markdown, Racket, Python; E19). Here it also
names the `#lang`s themselves.

## Principles

1. **Content, presentation and output stay separate.** A note is portable Markdown. Presentation is a style sheet
   (data, edited through a visible Styles panel, never hand-typed). Output is a renderer. Programmable structure lives in
   extensions and recipes, not in the note file, so a note still reads the same in any editor.
2. **One layout engine for preview and export** (MDLIB.M3: #401 layout boxes, #402 native PDF renderer), so WYSIWYG
   cannot drift from the printout. Slides are the simpler test of it: fixed frames, no text flowing between pages.
3. **Borrow ideas, not pipelines.** Scribble's cross-references, numbering and indexes; Pollen's source, tree,
   templates, outputs; Slideshow's pict-based slides. Scribble's PDF path needs LaTeX, so it is not the export path.
4. **Documents in these languages are programs.** Previewing runs their code. Preview is therefore explicit, sandboxed
   (time and memory limits), and asks before running a file from an untrusted location. Never auto-run on open.
5. **No new dependency without asking.** Scribble, Slideshow and pict ship with Racket and are already installed.
   Pollen is not installed and is a separate package: detect it like pandoc (#278), never bundle it.
6. **A built preview must not reach the network** (#431). In its sandbox a document can still read its own folder and
   Library folder and write what it read into its HTML. So once the worker has exited, Rackmac itself rewrites the
   output (`rackmac/preview-sanitize.rkt`): each page is re-written from allow-lists with a strict
   Content-Security-Policy first in `<head>`; only same-folder links, images, fonts and style sheets survive; web links
   keep their text and lose their address; meta refresh, `<base>`, frames, objects, forms, prefetch hints and event
   handlers go; scripts are only Scribble's own files, recognized by the SHA-256 of reviewed versions; CSS has no
   escapes, unknown functions or remote `url()`; every other file is deleted. That guarantees what the *HTML* can do:
   nothing in it names a place outside its folder, and the policy tells the engine to refuse a load a script builds.
   It cannot guarantee what the *viewer* does:
   - **(a) The default browser** is outside Rackmac's control: extensions that read pages, the browser's own
     prefetching and sync, and whatever a person does with text they copy. Scribble's scripts still run there, and a
     policy does not govern navigation (`location = ...`); ours are safe by review, not by the browser. The policy's
     `'unsafe-hashes'` and `file:` sources are standard but have not been checked in a real browser. So a browser
     preview of an untrusted document is not a promise Rackmac can make.
   - **(b) The embedded view** (#423, `WKWebView`) is Rackmac's: a navigation delegate that cancels every non-`file:`
     navigation (web links are *not* forwarded to the browser for a build from outside the Library), a
     `WKContentRuleList` that blocks every non-`file:` load, JavaScript off for untrusted builds, and read access
     limited to the build folder, kept outside `$TMPDIR` (the spike found WebKit ignores that limit inside it, and
     `preview-output-root` defaults to the temporary folder). The engine enforces these whatever the HTML says.

   **Rule:** the embedded view is the preview. The default browser is offered only for a document inside a Library
   folder, after an explicit confirmation that the page will open with the browser's full abilities; never for one
   from outside the Library. Sanitizing applies to both.

## Order

1. **M1 Scribble** as a Language, with a Preview command. First preview is the built HTML in the default browser,
   rebuilt on save, for Library documents only (principle 6). In parallel, a **spike** on an embedded web view (WKWebView through `ffi/unsafe/objc`, the route
   `rackmac/pasteboard.rkt` already uses). The embedded pane follows only if the spike says go.
2. **M2 Slideshow** as a Language, after a **spike** on capturing a slide file's picts to draw natively on a Rackmac
   canvas. Slide sorter and present mode come after.
3. **M3 Pollen**, optional: detect it, offer `.pmd`/`.pm`/`.p` Languages and a Start Server command, and explain how to
   install it when missing.

## Pollen page preview (proposal, 2026-10-17)

_A proposal for the owner, not a decision. It extends M3: today Pollen has a Language and Start Pollen Server
(`rackmac/pollen-server.rkt`), which runs a project's code with the person's own access. This section asks for a
**Preview** of one Pollen page that is limited the way Scribble's is. Line numbers are `main` at `3b80380`
(`rackmac/scribble-build.rkt` there, not the owner's unsaved edits). Measurements were made on 2026-10-17 with Pollen
3.2.4604.793 and Racket 9.3 on the development Mac, with throwaway projects outside the repository._

**Two findings come first, because they change the plan:**

1. **The sanitizer rejects ordinary Pollen pages.** It reads a page as XML (`rackmac/preview-sanitize.rkt:260-268`)
   and fails closed. Pollen's own tutorial template starts `<meta charset="UTF-8">` with no closing slash
   (`pollen/scribblings/third-tutorial-files/template.html.p`), and that page, like any page with an unclosed `<meta>`,
   `<br>`, `<img>` or `<link>`, comes back "could not be checked" (measured under "Risks"). Without a decision on this, most
   real Pollen projects would show an error instead of a preview. See "Risks", first item.
2. **Start Pollen Server is open to the local network today.** `raco pollen start` listens on every network address
   unless it is given `--local`; Rackmac does not pass it (`rackmac/pollen-server.rkt:48`;
   the option is in Pollen's `private/command.rkt:184,197`). Measured: with a server
   started that way, `lsof` showed it listening on `*` (every address, IPv4 and IPv6), and a request for the
   project's `pollen.rkt` to this Mac's own network address (not `localhost`) returned 200. That is a separate small
   fix (work item `pl-server-local`), listed here because the Preview sits beside it.

### How the Scribble preview works today

1. **Asked for, never automatic.** The Preview command (`rackmac/scribble-preview.rkt:114-120`) builds on a thread and
   hands the result back with `queue-callback` (:106-112); failures go to the Activity log (:86). Nothing runs on
   open or save.
2. **Trust.** A document inside a Library folder runs without asking; one outside asks once (:54-58, :22-31). The yes is
   kept in an in-memory table for the session only (:46) and is never saved.
3. **A separate process.** `build-scribble` (`scribble-build.rkt:160-182`) starts `scribble-worker.rkt` under the
   user's `racket`, in its own process group, with a scrubbed environment (only `PATH HOME TMPDIR USER LANG LC_* PLT*`,
   :187-194). Inside it, `racket/sandbox` runs the document (`scribble-worker.rkt:83-105`) with:
   - **may:** read its own folder and each read root (the Library folder that holds it), read the installed
     collections, ask whether any path exists, write inside the output folder (:89-95);
   - **may not:** write elsewhere, run a program, use the network, make a link (an added guard, :78-82), call `exit`,
     use the FFI or unsafe operations (tests/scribble-build-test.rkt:155-225);
   - printing is discarded (:86-88); time and memory are limited per step, 30 s and 512 MB
     (`scribble-build.rkt:45-46`).
4. **Hard stops from outside.** The parent kills the whole process group at a wall-clock deadline (twice the limit plus
   a 20 s start-up allowance, :224, :231) or when resident memory passes `2 × limit + 256 MB` (:52, :232), and drains
   the worker's output into capped buffers (:88-109).
5. **One result line**, parsed strictly (:129-145); the entry file must be a plain file directly in the output folder,
   not a link (:148-153). A failure carries a kind (time, memory, error, setup), a message, and a file and line when
   Racket gives one (`scribble-worker.rkt:30-69`, shown by `format-preview-failure`, `scribble-preview.rkt:62-70`).
6. **Sanitized after the worker has exited,** in Rackmac's own process (`scribble-build.rkt:199-210`;
   `preview-sanitize.rkt:471`): every page is rewritten from allow-lists under a strict Content-Security-Policy,
   links to the web lose their address, scripts must match reviewed Scribble files by SHA-256, and every file that is
   not an image or a font is deleted. If that fails the folder is emptied and the build is reported as failed.
7. **What it cannot do.** Cancel: only the deadline or the memory ceiling ends a build, the person cannot. Work on a
   copy: it reads the original folder in place, which is safe because it can write nowhere but the output folder.
   Show the page: today the Activity log only says where the page is (`scribble-preview.rkt:84`); the embedded view
   (#423) and refresh-on-save (#421) are still to come.

### What a Pollen page needs that a Scribble document does not

A Scribble document is one file whose code is in the file. A Pollen page is a source plus the project around it.
From the installed Pollen (`~/Library/Racket/9.3/pkgs/pollen/pollen/`) and runs of a small project:

- **Project code that is not in the page.** `pollen.rkt` is found by looking upward from the source
  (`private/project.rkt:13`, `find-upward-from`) and required into every page. The template comes from the page's
  metas, else `template.html.p`-style defaults found upward (`render.rkt`, `get-template-for`, :479). A preprocessor
  (`styles.css.pp`), a pagetree (`index.ptree`) and other pages can all be reached from one page.
- **A project root.** `current-project-root` is the current folder when Pollen loads (`setup.rkt:13`); cache keys and
  messages are relative to it. Rackmac already has a rule for the root: the nearest folder holding a `pollen.rkt`,
  never above the Library folder or the home folder, else the page's folder (`pollen-server.rkt:89-97`).
- **Writes beside the sources.** Pollen's cache goes into a `compiled/pollen/` folder next to each source it loads
  (`private/cache-utils.rkt:101-106`); `render-to-file` writes the page next to its source. Measured: a project with
  one page and one page in a subfolder had two `compiled/pollen/` folders after two renders, and a forced render added
  about three small cache files each time. A read-only run, the Scribble way, failed on the first write:
  `make-directory: write access denied for …/compiled/`.
- **A temporary file outside the project.** Rendering a `.pm` or `.pmd` page copies its template through
  `make-temporary-file` (`render.rkt:427`), into `$TMPDIR`. The first sandboxed run failed there
  (`copy-file: write+delete access denied for /var/folders/…/pollentmp…`). With `TMPDIR` set to a folder inside the
  project copy it worked.
- **Source kinds and names.** `.pm` (markup), `.pmd` (Markdown with commands), `.p` (a template or plain-text
  source), `.pp` (a preprocessor), `.ptree` (a page tree). The output name drops the source ending
  (`index.html.pm` → `index.html`, `file.rkt`/`->output-path`), and a "poly" source can make several kinds. `render`
  returns the text of the page as a string (measured for `.pm`, `.pmd` and `.pp`); for a `.ptree` it fails
  ("no valid rendering function"), so a pagetree is not a page.
- **Pages link to other things the project makes.** The tutorial page links `styles.css`, which exists only as
  `styles.css.pp`, and "previous" and "next" pages that exist only as sources.
- **The server path, which already exists.** Start Pollen Server runs the whole project under the person's own access
  (`pollen-server.rkt:19-21`: "the confirmation is the guard"), asks for every project including those in the Library
  (:203-210), and serves every file in the project folder.

### The proposal

**One page, one copy, one sandboxed render.** The idea, proved by a prototype that is not in the repository:

1. **Choose the root** with `pollen-project-folder` (reused as is).
2. **Copy the project** into a fresh folder under `preview-output-root` (the same `rackmac-preview-…` folders Scribble
   uses). Skip `compiled/` and other hidden folders, the Publishing output folder, and links (never followed). Refuse
   with a plain message beyond the sanitizer's own caps (5,000 files, 256 MB: `preview-sanitize.rkt:449-450`).
   Measured: Racket's `copy-directory/files` copied 89 MB in 603 files in 171 ms (`cp -c` on APFS: 60 ms; the Racket
   copy is portable and fast enough).
3. **Render in a worker** (`rackmac/pollen-worker.rkt`, a sibling of `scribble-worker.rkt`, standard libraries only),
   started the same way: separate `racket`, own process group, scrubbed environment, with `TMPDIR` set to a folder
   inside the copy. Inside `racket/sandbox`: read and write the copy only, and the same "exists" permission, no-links
   guard, discarded output and limits as Scribble. The worker sets the current folder to the copy, calls Pollen's
   `render` on the page, and writes the string to the page's output name in the copy.
4. **Sanitize the copy in place** (it is the output folder). This deletes the sources, `pollen.rkt`, the caches and
   every other non-image, non-font file, and keeps images, fonts and style sheets in subfolders (measured: `img/a.png`
   and `styles.css` kept; `pollen.rkt`, `other.html.pm`, `notes.txt`, `compiled/` removed; `<script>` and `../` links
   removed).
5. **Report** as Scribble does (`scribble-preview.rkt:72-86`): the page's location, and how many items sanitizing
   removed.

Measured, 2026-10-17: a one-page project 340–600 ms in the sandbox (about 0.5 s for the same render outside it); the
Pollen tutorial's two pages 830–950 ms; a page two folders deep 730 ms; a 603-file, 89 MB project 600 ms plus the
171 ms copy. The 30 s and 512 MB limits are therefore generous; keep them as parameters like Scribble's.

**What the sandbox stopped, measured with a throwaway `pollen.rkt` that tried each thing** (these become tests):

| The project's code tried to… | Result |
|---|---|
| write a file in the home folder | `open-output-file: write+delete access denied`; no file was made |
| read `~/.zshrc` | `read access denied` |
| list the folder above the project | `directory-list: read access denied for ..` |
| run `echo` | `subprocess: execute access denied for /bin/sh` |
| open a network connection | `tcp-connect: network access denied` |
| loop forever (5 s limit) | `out of time`, after 5.0 s |
| allocate 400 MB (256 MB limit) | `out of memory` |
| call `exit` | `terminated (exited)`; the worker lived to report it |
| make a link | `no links` |

Not probed, and needed in the tests: the FFI and unsafe operations, a planted compiled helper, and an output folder
filled with links; Scribble's tests cover these for its own loading path (`tests/scribble-build-test.rkt:192-225`), and
Pollen loads `pollen.rkt` through a different path. One thing the sandbox does not hide: `HOME` is kept in the
environment, so a page can print the home folder's path (it printed `/Users/marc`). Scribble has the same exposure.
Racket needs `HOME` to find a per-user Pollen, so it stays; the page cannot read anything there.

**Which files it may read.** Only the copy, plus the installed collections. Unlike a Scribble document in the Library
(`scribble-preview.rkt:111`, which may read the whole Library folder), a Pollen page gets no read root: it only needs
its own project. The cost: a page that reaches above the project root (`(require "../shared.rkt")`, an image in a
sibling folder) fails with a "read access denied" naming the path; the message should say "this page uses a file
outside its project, which Preview cannot read; Start Pollen Server can".

**Where output goes.** `rackmac-preview-…` under `preview-output-root`, as for Scribble; the previous folder for the
same page is deleted when the next build succeeds (`scribble-preview.rkt:72-86` pattern). A failed build removes its
folder (`scribble-build.rkt:180-181`).

**Cancellation and time.** Scribble has none. Pollen pages build in about a second, but a project with a slow
`pollen.rkt` can take the full limit. Proposed: `build-pollen` also returns a `cancel!` that the loop already polling
every 0.25 s (`scribble-build.rkt:227-233`) checks, ending in `kill!`; the Preview command shows "Stop Preview" while
it runs. The deadline and memory ceiling stay as the backstop. The same change would give Scribble the same button
(work item `pl-cancel`).

**Errors.** Measured: `◊(unbound-thing 1)` in a Pollen page is not an error; Pollen treats an unknown name as a tag
and writes `<unbound-thing>`. So an "error" here means a Racket error in `pollen.rkt`, a template or a page
expression, or a sandbox stop. They arrive as for Scribble: kind, message, file and line, with the project folder
as the only root for locating the line (`scribble-worker.rkt:30-46`), shown in the Activity log through
`format-preview-failure`. A page that makes no HTML (a `.pp` giving CSS, a `.ptree`, a `.txt`) says "this source makes
a style sheet, not a page; preview a page that uses it" instead of an error. On failure no old page is shown as if
it were current.

**Links to other pages and to files the project makes.** v1: the page is previewed alone. Style sheets and other
files made by a preprocessor are rendered into the copy before sanitizing when the page links them directly (one
level, a count cap), so the tutorial page keeps its look. A link to another page stays a same-folder link that points
to nothing, because that page was not built. Later (`pl-linked-pages`): the embedded view (#423) turns a click on such
a link into "render that page", which is the natural way to read a Pollen project.

**Relation to Start Pollen Server.** They answer different needs and neither replaces the other.

| | Preview page (proposed) | Start Pollen Server (today) |
|---|---|---|
| Runs | one page, in a limited process, on a copy | the whole project, as the person |
| Needs a yes | only outside the Library (see the decision below) | always, every session |
| Port and network | none | a port; **open to the network until `pl-server-local`** |
| Scripts, project `.js` | removed by the sanitizer | run |
| Live reload, dashboard, all pages | no | yes |
| Good for | a quick, safe look at the page being written; untrusted projects | a trusted project, real navigation |

They share project-root and Racket lookup and Pollen detection (`pollen-detect.rkt`), and the Preview needs the same
"Pollen is installed" test as the server commands. The server's confirmation text could add one line: "Preview Page
runs without these abilities."

### Risks

1. **The sanitizer's XML reader versus ordinary Pollen HTML (decision needed).** Measured with the project's own
   `sanitize-preview-folder!` on small pages: `<!DOCTYPE html>`, `&nbsp;`, `&amp;` and numeric entities are fine; each of
   an unclosed `<meta charset="utf-8">`, `<br>`, `<img>` and `<p>` on its own makes the page "could not be read as
   well-formed HTML", and the build fails because it is the entry page. Pollen's `->html` writes `<br/>`, but the template is the author's own text, and the official
   tutorial's is not XML. Options: (a) **document the rule** (templates must be well-formed; `<meta charset="UTF-8"/>`)
   and show it in the error, cheap but a poor first experience; (b) **an HTML5-tolerant reader** feeding the same
   allow-list writer, which is `html-parsing` (not installed here: `(require html-parsing)` fails with "collection not found") or
   `html-lib`, which `preview-sanitize.rkt:23-27` records as having mis-read `<script>` and `<style>` content. Either
   is a new dependency, which principle 5 reserves for the owner; (c) a small closing pass in Rackmac that closes
   the HTML5 void elements (`meta link br hr img input source wbr`) before reading, then keeps the strict reader.
   It would not repair omitted end tags such as an unclosed `<p>` or `<li>` (also measured to fail), which a
   hand-written template can contain.
   Recommendation: (c) first, with the sanitizer's tests extended, because it adds no dependency, keeps the
   "fail closed" property and covers the official tutorial; revisit (b) if (c) proves too narrow. Also note: a Pollen project's own `.js` is removed
   (only reviewed Scribble scripts survive), so a page that depends on its scripts shows without them.
2. **Server exposure.** See the second finding above. The fix is one argument; the confirmation text should also stop
   saying only "network" when the server is open to others.
3. **`racket/sandbox` limits the language's capabilities; it is not an operating-system sandbox.** Scribble already
   accepts this; Pollen adds more code paths (template evaluation, `include-template`, `racket/place` in parallel
   rendering which the worker never uses). The FFI/unsafe/planted-helper tests above are the gate for shipping.
4. **Stale or surprising results.** A fresh copy never reuses Pollen's cache, which is why the output always matches the
   saved sources; unsaved changes are not in the page, and the message says so as for Scribble
   (`scribble-preview.rkt:85,103`; test at `tests/scribble-preview-test.rkt:154`).
5. **Collisions with the owner's open work.** Sharing `run-worker` between Scribble and Pollen means editing
   `scribble-build.rkt`, which has unsaved edits in the main checkout; do the extraction after they are committed, or
   duplicate first and merge later.
6. **Pollen versions.** Everything above is Pollen 3.2.4604.793 on Racket 9.3. The worker should show Pollen's own
   message verbatim when `render` fails in a way not seen here.

### Work items

Sizes: S under half a day, M one to two days, L three to five.

| Item | Size | What | Tests it needs |
|---|---|---|---|
| `pl-copy` | S | Copy the project root to a fresh folder: skips, links not followed, caps, clear message when too large | a tree with `compiled/`, a hidden folder, a link and a large file; the copy has none of them and the original is untouched |
| `pl-worker` | M | `pollen-worker.rkt` and `pollen-build.rkt` (found by name like `scribble-build.rkt`; result line, failure kinds, hard stops, scrubbed environment plus `TMPDIR`) | the table above, one test each; also FFI, unsafe, planted helper, links in the output, a forged result, a stand-in worker that ignores limits (killed), no worker left behind; copies `scribble-build-test.rkt` where it can |
| `pl-preview` | S–M | Preview works on Pollen sources: one command that chooses the Scribble or Pollen build by file kind; messages; "not a page" for `.pp`/`.ptree`; stale-save note | the shape of `tests/scribble-preview-test.rkt` (11 cases): Library vs outside, decline runs nothing, failure goes to the Activity log with file and line, nothing runs on open or save |
| `pl-assets` | S | Render a directly linked `.pp` (CSS) into the copy before sanitizing; count cap | the tutorial project: `styles.css` present and kept after sanitizing |
| `pl-html` | M–L | Close void elements before the strict reader (or the owner's other choice from Risks 1) | the sanitizer tests plus: tutorial template, `<br>`, `<img>`, `<meta>`, `<link>`, nesting, no-change for XML-clean input, and still-rejected cases (a `<script>` hidden by closing) |
| `pl-cancel` | S | `cancel!` handle and Stop Preview, for Scribble too | cancel mid-build kills the group and leaves nothing; cancel after finish is harmless |
| `pl-trust` | S | Remembered trust per project, if the owner chooses B below | see the decision |
| `pl-server-local` | S | Start the server with `--local`; update the confirmation and the doc | the launcher's arguments contain `--local`; a test that the stand-in receives it |
| `pl-linked-pages` | M | Later, with #423: a click on a link to another page renders that page | with the embedded view |
| `pl-cache-keep` | S | Optional: keep the copy per project to reuse Pollen's cache (measured warm render 0.32 s versus 0.46 s forced; likely not worth it) | skip unless measured need |

Rough total: about 6–9 days, of which `pl-html` is the uncertain part. Order: `pl-server-local` anytime (it fixes a
live exposure); then `pl-copy`, `pl-worker`, `pl-html`, `pl-preview`, `pl-assets`, `pl-trust`, `pl-cancel`.

### Owner decision: does Rackmac remember trust per project?

**The constraint that decides it:** for the server, the confirmation is the only guard (`pollen-server.rkt:19-21`), so
it should keep asking. For the Preview, the sandbox is the guard and the question is a second line, as for a Scribble
document outside the Library.

**The question.** When a person previews a page of a Pollen project outside the Library, should the yes be kept so
that opening it a second time, even after quitting Rackmac, does not ask again? (If the Preview follows Scribble's
rule, a project inside a Library folder never asks, so the question only touches projects outside it.)

| Option | What is stored, where | Revoking | Notes |
|---|---|---|---|
| **A. Per session** (today, for both Scribble and the server: `scribble-preview.rkt:46`, `pollen-server.rkt:111`) | Nothing saved | Quit Rackmac | Safe; a lawyer working in a project folder outside the Library is asked each launch |
| **B. Remember per project, for Preview only** | A list of project folders (the normalized folder path, as `pollen-project-folder` finds it) in Rackmac's settings file, `~/.config/rackmac/settings.rkt` (`rackmac/platform.rkt:15-18`, `rackmac/settings.rkt:50`), shown in Settings as "Trusted Pollen projects" | A Remove button on each row; Remove all; a folder that no longer exists is dropped when the list is read | The server is never remembered. Trust follows the folder's path, not its contents |
| **C. A marker inside the project** | A file in the project | Delete the file | **Rejected:** a project that is shared or synced could arrive already trusted |

**Recommendation: B, for the Preview only, never for the server.** The Preview is limited, so the thing being
remembered is small, and a daily user of an outside-the-Library project is the person the question would annoy most.
The question is worded as a choice of the answer: "Run Preview" / "Always for this project" / "Cancel", so a yes is
never saved by default. Refinement, not a requirement: record the SHA-256 of `pollen.rkt` with the folder and ask
again when it changes, so a project that changes under the person asks again; it is cheap but adds a rule people have
to understand.

If the owner prefers A, nothing else changes and `pl-trust` is dropped.

### Could not verify

- The page in the embedded view (#423 is not built), and the browser opening rule for a Pollen build in the Library.
- Whether the macOS application bundle finds the user's `racket` and the per-user Pollen in the same way; every
  measurement used a plain `racket` on the command line.
- `current-project-root` for deeper nesting than two folders, poly targets (`.poly.pm`), `.p` templates with
  external renderers, and `compile-cache-active` and similar settings put in `pollen.rkt`.
- The FFI, unsafe and planted-helper cases for Pollen (see the table).
- Other Pollen or Racket versions; other machines (the exposure check used this Mac's own `en0` address, a
  throwaway project and one port, never a second device, and the server was stopped afterwards).
- Rackmac's own commands were not run (no GUI), so the proposal is built from the code, from Pollen's source and
  from standalone scripts that copy the worker's approach and call `sanitize-preview-folder!`.

## Later, not yet filed

The Styles panel and style-sheet model; Page View (WYSIWYG from the shared engine); no-code components inserted from a
menu (needs an mdlib directive extension: a format commitment to make deliberately); the Racket component layer on the
extension API (E11); page setup, headers and footers; legal formats (numbered paragraphs, pleading paper, Bates
numbering, tables of contents and authorities). Filed when the layout engine is far enough along to plan against.

## Open risks

- A native view embedded in a racket/gui canvas is fiddly; hence the spike.
- Browser preview shows content, not page-accurate layout. That is acceptable for editing a language, not for WYSIWYG.
- Depends on language groundwork still open in E19 (#310 Racket lexer coloring, #315 scoped Run).
