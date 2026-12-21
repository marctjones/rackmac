# Spike #425: capture a Slideshow file's slides as bitmaps, without Slideshow's window

_The prototypes ran on racket/gui and were removed with it (#793, 2026-12-21); the results below stand. To read or run them: `git show 92d3657:docs/spikes/slideshow-capture.rkt` (and slideshow-worker.rkt), with racket/gui installed._

_Milestone E22.M2, epic E22 Publishing (#429). Prototype: `docs/spikes/slideshow-capture.rkt` (driver and checks),
`docs/spikes/slideshow-worker.rkt` (the sandboxed worker), samples and probes in `docs/spikes/slideshow-samples/`.
Tested 2026-09-28 on macOS 26 (Darwin 25.6), Apple Silicon, Racket 9.3 [cs]._

## Verdict: GO for native slide capture, with conditions

A `#lang slideshow` file can be run in a separate, sandboxed `racket` process that hands back one PNG per slide
(1024x768 and a 256x192 thumbnail), the slide count, and each slide's title, without constructing any Slideshow
frame. The worker runs under the unchanged parent from #420 (`build-scribble` in `rackmac/scribble-build.rkt`, with
`scribble-worker-path` pointed at the slide worker), so the scrubbed environment, the wall-clock kill, the memory kill
and the capped output are the ones already in production. Every check in the script passes (3 full runs after the last fix), and the
20-slide file takes about 1.4 s from process start to result.

There is one open safety gap and two missing features: a slide file can still construct a racket/gui window (not
mitigated here, see "What did not work"); there is no source location per slide for click-to-jump; and the preview
gets bitmaps, not picts, so present mode needs its own render at display size.

The three facts that decide it:

1. **The capture hook is real, public and small.** `slideshow/slide` links its core unit with whatever
   `current-slideshow-linker` (from `slideshow/param`) holds when it is instantiated; the module's own comment names
   this as the way to swap the viewer, and the documented `get-slides-as-picts` (`slideshow/slides-to-picts`) is built
   on it. Replacing the linker with a config unit (fixed 1024x768 page) and a viewer unit that only collects each
   `sliderec` means neither `cmdline@` (which parses argv and calls `get-display-size`) nor `viewer@` (which
   constructs the talk frames) is ever invoked. The worker asserts its linker was called exactly once, so a failed
   attach cannot quietly fall back to the real viewer.
2. **It runs under racket/sandbox, and drawing is sandboxed too.** `make-module-evaluator` with
   `sandbox-gui-available #t` and `sandbox-namespace-specs` =
   `(list make-gui-namespace 'slideshow/param 'slideshow/core)` shares the worker's instances of racket/gui/base,
   the linker parameter and the `sliderec` struct. The slides are drawn inside the sandbox
   (`call-in-sandbox-context`, which applies the evaluation limits), because a slide's drawer is the file's code. Only
   PNG bytes leave the sandbox, so the sandbox needs **no write permission at all**, which is stricter than the Scribble
   worker. Probes for environment secrets, writes, reads outside the folder, network, subprocesses and FFI are all
   blocked, both while loading and while drawing; endless loops in either step and runaway allocation are stopped.
3. **It is cheap.** 20 slides: about 130 ms to run the file, about 700 ms to draw 20 slides at both sizes and encode 40
   PNGs, about 1.4 s wall from process start to result (nine runs over three sessions: 1328-1437 ms, one outlier of 2133 ms under load).
   Peak resident memory 416 MB (racket/gui/base alone is 293 MB).

## How to run it

```
racket docs/spikes/slideshow-capture.rkt                 # all checks, about 20 s; prints PASS/FAIL, exits 0 if all pass
KEEP=1 racket docs/spikes/slideshow-capture.rkt          # same, but keeps the PNG folders it prints
racket docs/spikes/slideshow-capture.rkt FILE.rkt        # capture one file, print the index
racket docs/spikes/slideshow-worker.rkt [--condense] FILE.rkt OUT-DIR SECONDS MB   # the worker alone, unsandboxed parent
```

The driver never loads racket/gui and opens no window. Nothing is judged by looking: slide counts and titles come
from the worker's index, image sizes are read back with `read-bitmap`, "drawn" means enough non-white pixels, a
custom assembler is detected by red pixels, and the draw-time probe paints green or red depending on what it could
reach. The driver checks with `pgrep` that no worker is left running, and removes its output folders at the end.

## The calls that worked

| Step | Call |
|---|---|
| Keep the worker in the background | `(register-process-global #"Racket-GUI-no-front" #"yes")` before racket/gui/base loads (as `rackmac/no-front.rkt`) |
| Replace Slideshow's viewer | `(current-slideshow-linker (lambda (core@) (compound-unit ... )))` from `slideshow/param`, set (not `parameterize`d) before the file loads; units from `slideshow/sig` (`config^`, `viewer^`, `core^`) |
| Page size | the `config^` unit: `use-screen-ws`/`use-screen-hs` = 1024/768 for every aspect, `condense?`, `printing? #f` |
| Collect slides | the `viewer^` unit's `add-talk-slide!` keeps `(list sliderec (get-margin))`; `retract-talk-slide!` and `most-recent-talk-slide` keep `retract-most-recent-slide` and `re-slide` working |
| No-ops the file may call | `set-init-page!` (what `start-at-recent-slide` calls), `set-page-numbers-visible!`, `enable-click-advance!`, `set-use-background-frame!`, `add-click-region!` (`clickback`), `add-interactive!` (`interactive`), `set-spotlight-style!`, `done-making-slides` |
| Run the file | `make-module-evaluator` with `sandbox-gui-available #t`, `sandbox-namespace-specs (list make-gui-namespace 'slideshow/param 'slideshow/core)`, read-only path permissions for the file's folder |
| Slide metadata | `sliderec-title` (the `#:name` if given, else the `#:title`, else `#f`), `sliderec-page`, `sliderec-page-count`, `sliderec-aspect`, `sliderec-comment` (from `slideshow/core`) |
| Draw one slide | `(send dc set-scale (/ w 1024) (/ h 768))`, then `((sliderec-drawer rec) dc margin margin)` on a `bitmap-dc%` over `(make-bitmap w h #f)`; the same arithmetic as `get-slides-as-picts` |
| Draw inside the limits | `(call-in-sandbox-context ev thunk)` (default `unrestricted? #f`, so the evaluation limits apply); one call draws every slide at both sizes |
| Get the pixels out | `(send bm save-file (open-output-bytes) 'png)` inside the sandbox; the worker writes the bytes |
| Parent | `(parameterize ([scribble-worker-path slide-worker]) (build-scribble file #:time-limit s #:memory-limit mb))`, unchanged; the entry file is an index `slides.rktd` beside `slide-NN.png` and `thumb-NN.png` |

## Results, check by check

**Sample 1** (`text-and-images.rkt`: `t`, `bt`, `it`, `tt`, `para`, `bitmap` of a PNG beside the file, scaled bitmap,
shapes, `frame`, an untitled slide): 4 slides, titles `"Rackmac Slides"`, `"A paragraph and an image"`,
`"Shapes and colour"`, `#f`. Every slide 1024x768 plus a 256x192 thumbnail, all drawn.

**Sample 2** (`items-and-columns.rkt`: `item`/`subitem`, `'next` steps, `'alts`, a two-column `ht-append` of
`item #:width` columns, a slide made under a custom `current-slide-assembler`, a `#:name` different from its
`#:title`, and calls to `set-page-numbers-visible!` and `start-at-recent-slide`): 9 slides. `'next` gives one slide per
step (three "Build-up" slides) and `'alts` one per alternative; with `--condense` the count is 7 and the build-up is one
slide with `page-count` 3. The file's own assembler is honoured (its red title is in the bitmap). The `#:name` wins
over `#:title` as the recorded title (core.rkt 348-351), so a slide sorter shows the name.

**Timing** (`twenty.rkt`, 20 slides of mixed text, items, an image and two columns; each run a fresh process, as a
preview would be): wall 1328-1437 ms; inside the worker 124-138 ms to run the file, 668-721 ms to draw and encode
both sizes (about 35 ms per slide), 3 ms to write. Without the sandbox (`get-slides-as-picts` directly) the whole
process was 0.75 s, so the sandbox, the second size and the parent's polling cost about 0.65 s.

**Safety, through the real parent** (a secret put in the driver's environment before starting the worker):

| Probe | Result |
|---|---|
| `getenv` of the secret | not visible (scrubbed by the parent) |
| write beside the slide file, write to the temp folder | blocked |
| read `/etc/hosts` | blocked |
| `tcp-connect` | blocked |
| `system` | blocked |
| `dynamic-require 'ffi/unsafe` | blocked |
| the same network/read/write, from inside a `dc` drawer at render time | blocked (drawer painted green) |
| endless loop while loading (5 s limit) | stopped, `time`, "while loading", 5.6 s |
| endless loop while drawing (5 s limit) | stopped, `time`, "while drawing", 5.7 s |
| unbounded allocation (256 MB limit) | stopped, `memory`, under 1 s (either the sandbox or the parent's RSS ceiling gets there first; both report `memory`) |
| `(exit 3)` | reported as an error, "the slide file called exit" |
| processes left afterwards | none |

## What did not work, or is not done

- **`get-slides-as-picts` as is.** It works headless (4, 8 and 20 slides, correct 1024x768 picts), but: it needs the
  path as a *string* (a `path` fails its `(file ,path)` module path, a contract error); it returns bare picts, so titles,
  page numbers and aspect are lost; and it `dynamic-require`s the file in the calling process with no sandbox. The
  worker therefore carries its own copy of the ~40-line linker instead of calling it.
- **A slide file can still make a window.** racket/gui/base is necessarily in the file's namespace (`slideshow/slide`
  requires it), so `(new frame% ...)` is available. Not tested, by design: constructing a frame promotes the process
  to a regular app (Dock icon) per racket/gui's `mred/private/wx/cocoa/queue.rkt`, and showing it would put a window
  on screen. The no-front global keeps it from taking focus, nothing more. An OS-level block was tried: under
  `sandbox-exec` with the WindowServer Mach services denied, racket/gui/base **crashes while loading** (a Swift
  "Array index out of range" fatal error), so that route is closed. The same `sandbox-exec` with only `(deny network*)`
  works with racket/gui loaded and the capture succeeds, which is relevant to #431/#432.
- **No source location per slide.** For click-to-jump (#427) the stack at `add-talk-slide!` was inspected: under
  Racket CS the frames are Slideshow's own (`core.rkt`) and then `body of 'text-and-images` with no source location,
  so the line of the `(slide ...)` call is not available at run time. Options, none tried: match top-level `(slide ...)`
  forms read (not run) from the source to slides by order (fails for loops and helper functions, and a form with
  `'next` makes several slides); compile the file with errortrace (call-site locations, slower); or a Rackmac-supplied
  `slide` wrapper macro that records `(syntax-line stx)`.
- **Picts do not cross the process boundary.** The app receives PNGs. Present mode (#427) needs a render at the
  display size (and `#:backing-scale 2` on Retina), which is a second worker run or a worker kept alive.
- **Not captured**: page numbers (drawn by Slideshow's viewer, not part of the slide; `set-page-numbers-visible!` is a
  viewer request), transitions, `slide/timeout` timing, `clickback` and `interactive` behaviour, and commentary
  display (`sliderec-comment` is recorded as present/absent only).
- **Not tested**: widescreen slides (`#lang slideshow/widescreen` or `#:aspect 'widescreen`). The config here maps every
  aspect to 1024x768; `sliderec-aspect` is recorded, and `get-slides-as-picts` shows the letterbox arithmetic to copy.
  Also untested: files that put their slides in a `slideshow` or `main` submodule (Slideshow's `start.rkt` runs the
  first that exists; the worker runs only the module body); `--condense` cannot reach the worker through
  `build-scribble`'s fixed argument list (tested only by running the worker directly).
- **Output lands in `$TMPDIR`** (the parent's default). Fine for bitmaps shown natively; the WKWebView caveat about
  `$TMPDIR` read access does not apply.

## Leads checked in the source

- `slideshow/slide` (slide.rkt): `define-values/invoke-unit ((current-slideshow-linker) core@)`; the comment above it
  names `slides-to-picts.rkt` as the example. `slideshow/param`: the default linker links `cmdline@` + `viewer@`.
- `current-slide-assembler` (core.rkt 321): a parameter the *file* uses to lay out title and content; it is not a
  capture hook. It keeps working under capture (checked).
- `start-at-recent-slide` (core.rkt 639): only calls `viewer:set-init-page!`, a no-op in the capture viewer.
- `set-page-numbers-visible!`: a `viewer^` entry; no-op here.
- `slideshow/start` is in the `slideshow-exe` package (`share/pkgs/slideshow-exe/slideshow/start.rkt`), not
  slideshow-lib; it is what `bin/slideshow` (Slideshow.app) runs. It installs its own security guard unless `--trust`
  (no writes outside the temp folder, no subprocesses, no network), but no time or memory limits.
- Flags (cmdline.rkt 99-113): `-p` opens the **print dialog**, `-P` writes PostScript, `-D`/`--pdf` writes PDF, `-x`
  is `--pdf -c -o <file>.pdf`, `--progress-none` avoids the progress frame.

## Cost

- Worker: about 210 lines (a standard-library-only module, like `scribble-worker.rkt`); the linker is the only
  Slideshow-specific part. Parent: no change for the prototype.
- Per preview: ~1.4 s and ~420 MB for a 20-slide file, in a process that then exits.
- What #426 would change in the parent: a worker path of its own (not `scribble-worker-path`), a way to pass options
  (`--condense`, sizes), no larger `preview-startup-allowance` (racket/gui adds well under a second), but the RSS
  ceiling (`2 x mb + 256`) must not go below about 512 MB for `mb`, since the worker's baseline is ~416 MB.

## Fallback

If native capture is dropped, two routes, both verified to exist, neither preferred:

1. **Slideshow's own PDF export.** `slideshow --pdf --progress-none -o out.pdf file.rkt` (run here through a wrapper that
   set the no-front global and called `(lib "slideshow/start")` with those arguments): 20 pages in 0.65 s, with page
   numbers. But it links the real `cmdline@` and `viewer@`: `get-display-size` is called and the talk frames are
   **constructed** (hidden, not shown; this run did construct them), it has only Slideshow's own guard, no limits, and
   racket/draw cannot read a PDF back, so bitmaps would need PDFKit through `ffi/unsafe/objc`. It is a good *export*
   command (#426 could offer "Export PDF" this way, in the same sandboxed parent), not a preview route.
2. **Launch Slideshow's own window** (`Slideshow.app` / `slideshow file.rkt`): full screen, separate app, no thumbnails,
   no integration, and the file runs with only Slideshow's guard.

## What #426 (Slideshow Language) must handle

1. The worker as a sibling of `scribble-worker.rkt`, sharing the parent: its own worker path, an options argument
   (condense, slide and thumbnail size, backing scale), and the result index read with the same `read-accept-*` guards.
2. Keep "never create a frame" true for our code: assert the capture linker was used (as here); set the no-front global
   first in the worker.
3. The frame gap: decide whether to accept it (the file runs only on an explicit Preview, after the trust prompt for
   files outside the Library) or to close it, e.g. by a `racket/gui/base` stand-in module for slide files (untested,
   and it would break files that use GUI features legitimately). Record the decision on #432.
4. Aspect: map `'widescreen` slides to 1360x766 (or letterbox them) using `sliderec-aspect`.
5. Run the `slideshow`/`main` submodule when present, as `start.rkt` does.
6. Report failures as #420 does (kind, message, "while loading"/"while drawing"); a file that makes no slides should
   say so rather than show an empty strip.
7. Tests: the checks in `slideshow-capture.rkt` port to `raco test` directly (no GUI in the test process).

## What #427 (slide preview pane) must handle

1. It shows bitmaps from the worker: thumbnails from `thumb-NN.png`, the selected slide from `slide-NN.png`, rebuilt on
   save; keep the last good set while a rebuild runs or fails.
2. Present mode renders at the screen's size and backing scale (another worker run, or a worker kept alive for the
   session; the latter must still be killed with the window and never outlive the app, see #432's orphan item).
3. Page numbers, if wanted, are drawn by the pane (Slideshow's viewer drew them, the slides do not contain them).
4. Click-to-jump needs a slide-to-source map that the run-time capture does not give (see above); decide the method
   before promising "both directions". Drag-reorder has the same dependency, plus slides made in loops or with `'next`,
   which do not map one-to-one to expressions.
5. `'next`/`'alts` steps appear as separate slides with the same title; group them in the sorter by title and
   `sliderec-page`, or offer condensed thumbnails (`--condense`) and full steps in present mode.

## Confidence

High that capture works on this Mac with Racket 9.3 CS: the hook is in Slideshow's own source and documented API,
and slide counts, titles, sizes, drawing, limits and blocking were measured, not assumed, over several full runs.
Medium on coverage: two real-looking samples plus a timing file are not every Slideshow feature (widescreen,
submodules, `interactive`, heavy `pict` animation libraries like `slideshow/play` were not tried). The frame gap and
click-to-jump are open and stated above.
