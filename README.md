# Rackmac

[![test](https://github.com/marctjones/rackmac/actions/workflows/test.yml/badge.svg)](https://github.com/marctjones/rackmac/actions/workflows/test.yml)

A modern, programmable editor and platform for office-worker apps that you can program in Racket. macOS,
Windows and Linux are equal targets; today Rackmac is built and tested on macOS only (see Platforms). Native shortcuts (Cmd on macOS, Ctrl on Windows and Linux), a command
palette, tabs, and a live, redefinable core: extend or reshape the app with ordinary Racket
code, no plugin API to learn beyond `#lang rackmac`. See [DESIGN.md](DESIGN.md) for the full
design, [docs/PRODUCT.md](docs/PRODUCT.md) ("The interface") for the visual design and
[docs/DEVELOPMENT.md](docs/DEVELOPMENT.md) for how to contribute.

## Run

From the repository, on your own settings:

    racket rackmac-shell/main.rkt

A file may follow, and `--safe` before it starts Rackmac with only its own parts. This is a notes editor: Markdown as source or
formatted, in tabs with a folder panel; Find, undo, saving and recovery after a crash; a palette of every command; and commands and
parts of your own, approved and loaded while it runs.

Once after cloning, and again after a pull that moves `rally/`, get and build what it needs (Racket 9.3 and Rust's `cargo`):

    git submodule update --init
    cargo build --release --manifest-path rally/native/rally-skia/Cargo.toml
    raco make rackmac-shell/main.rkt

When a part keeps Rackmac from starting properly, it comes up in safe mode by itself, at the latest at the third start. There the Parts window
turns the part off. Stop (Cmd+. on a Mac) ends a command that does not end.

## The old core

The rest of this file describes the old core, which runs from the tag `old-core`: `git checkout old-core`, then
`git submodule update --init`. On `develop` it does not compile.

    racket main.rkt [file ...]
    raco test tests            # 1,000+ tests; none opens a dialog or waits for a click

Needs Racket 9.x with the GUI libraries (the standard distribution).

To build a double-clickable `Rackmac.app` that runs on a Mac without Racket (the Windows and Linux packages are
still to come):

    racket tools/build-mac-app.rkt --smoke     # writes dist/Rackmac.app (about 92 MB), then tests it

It installs the app and Markdown packages into a private directory under `dist/build` (never
into your own Racket), runs `raco exe --gui` and `raco distribute`, and sets the app's name,
icon, version and document types (`.md`, `.markdown` and `.txt` files list Rackmac under Finder's
Open With). `--smoke` then starts the built app headless (`RACKMAC_SMOKE=1`: it loads everything,
prints one line per check and quits without showing a window) with no Racket or Homebrew on
`PATH`. The app is not signed (#20): a copy built on this Mac opens normally, but one downloaded from
elsewhere is refused at first launch until allowed in System Settings > Privacy & Security
("Open Anyway"). Pandoc (Word import and export) is found in `/opt/homebrew/bin` or `/usr/local/bin` even
when the app is started from Finder. Inside the app, extensions may require the app's public modules ("Writing an
extension" below) and the libraries the app itself contains (`racket/base`, `racket/list`, `racket/string`, `racket/date`,
`racket/gui/base`, ...), not other installed collections.

What is verified: the automated tests (commands, keymaps, key-event normalization, the picker
dialog driven by timers, startup, the extension loader, find/replace matching, and the app's window on
Rally's headless host, `tests/rally-window.rkt`), and a launch on macOS (Apple
Silicon) that renders correctly. Real keystrokes in the live window were exercised on 2026-10-11
with the opt-in OS-level driver `tests/live/live-driver.rkt` (`RACKMAC_LIVE=1`; see
`tests/live/README.md`): typing, Cmd+S, Cmd+B, Cmd+Z, Shift+Cmd+P palette, Cmd+F, Cmd+N/W, menu
click, Cmd+, and paste reached the buffer and ran commands (24 checks passed, 2 skipped). That run
found and fixed the cause of the earlier "no dispatch" report: every Shift+Cmd and Option+Cmd
shortcut was dead because the GUI library reports Command as a Control character in the event's
alternate key codes (`rackmac/input.rkt`). **What is not verified live:** Shift+Tab, Shift+Cmd+[ and
] by real keypress, mouse drag, clicking a Library item, the start-screen focus path, the built
`Rackmac.app`, and anything on a real Windows machine (the Windows key mapping is unit-tested with
a simulated platform only).

The command palette (`rackmac/ui/palette.rkt`) sits over the top third of the main window with
Command, Category and Shortcut columns, a footer showing the highlighted command's help text,
and a helpful empty state. Help > Keyboard Shortcuts opens the same kind of picker over every
default shortcut on both platforms, grouped by category and filterable by typing; Enter runs
the selected command. "Shortcuts as Text" keeps the plain-text list.

## Customize: `#lang rackmac`

`Cmd+,` (macOS) / `Ctrl+,` (Windows and Linux) opens `~/.config/rackmac/init.rkt` (`%APPDATA%\rackmac\init.rkt`
on Windows), creating it from a template. Extension files are ordinary Racket modules written in
the `rackmac` module language: `racket/base` plus the whole public API, with nothing to require.

```racket
#lang rackmac
(extension-info #:name "My init" #:requires-api 1 #:doc "Personal customizations.")

(define-command (shout)
  #:title "Shout" #:doc "Upper-case the selection." #:keys ("Mod-Shift-u")
  (replace-selection! (string-upcase (selection-string))))

(bind-key! "Mod-b" 'shout #:mode 'racket-mode)     ; per-mode binding
(add-hook! 'after-save (lambda (b) (message "saved ~a" (send b get-name))))
```

`Mod` means Cmd on macOS and Ctrl on Windows and Linux. Select code anywhere and press `Mod-Enter` to
evaluate it in the running editor; redefining a command takes effect immediately.
Set `RACKMAC_HOME` to use a different config directory, `RACKMAC_THEME=dark|light` to force a theme, and
`RACKMAC_NO_FRONT=1` to open the window without taking keyboard focus, and
`RACKMAC_KEYLOG=1` to log every key event the editor receives (and what it dispatched) to stderr, which helps debug shortcuts.

### Command metadata

`define-command` takes optional metadata that the menus, palette and Describe screens read:
`#:title` (the name people see), `#:aliases` (extra search terms — plain words people might type),
`#:help` (one plain sentence), `#:icon` (for the toolbar), `#:when` (a thunk: does the command apply
right now?), plus `#:doc`, `#:keys`, `#:menu`. A command's symbol name never changes when its title
does, so `bind-key!` and `run-command` in your init file keep working. `define-mode` takes `#:label`
(what people see, e.g. "Plain Text"). Typing `paste` in the palette finds Paste, and Describe shows
every alias.

### Toolbar

The toolbar is built from a registry that extensions use too:

```racket
(add-toolbar-item! 'shout #:group 'text)                 ; a button for your command (#:icon on the command)
(add-toolbar-item! 'run-selection #:mode 'racket-mode)  ; only for Racket documents
(remove-toolbar-item! 'find)
```

Buttons dim when a command's `#:when` says it does not apply, hovering shows the name and shortcut in the
status bar, and View → Show Toolbar hides the row. Items are removed when their extension unloads.

### Context menus

Right-click in the editor (or Ctrl-click on macOS) for a native menu built from a registry, same shape as
the toolbar's:

```racket
(add-context-item! 'shout #:group 'text)                 ; adds "Shout" to the menu
(add-context-item! 'run-selection #:mode 'racket-mode)  ; only for Racket documents
```

The default menu is Cut, Copy, Paste, Select All and Find; Racket documents add Run Selection, and any
code Language adds Toggle Comment. Items are enabled from `#:when`, just like the menu bar and toolbar; a
click outside the current selection first selects the word under the pointer. Right-click a tab for Close,
Close Other Tabs, Close Tabs to the Right, Copy Path and Reveal in Finder/File Explorer.

### Status bar

Left, the message segment (the same text `message`/`log-message` write to the echo area). Right, segments
from a registry extensions use too:

```racket
(add-status-segment! 'shout-count (lambda () (format "~a shouts" (shout-count))) #:command 'shout)
(remove-status-segment! 'shout-count)
```

The built-ins are position (opens Go to Line), word or selection count (words only for prose Languages),
encoding, line ending (LF/CRLF, opens Line Endings…), Language (opens the Language picker) and zoom
percentage (click to reset). A segment hides itself by having its thunk return `#f` (that is how the word
count disappears for code Languages); hovering a clickable one underlines it and shows a hint in the message
area. Segments are dropped, lowest `#:priority` first, when the window is too narrow for all of them, and
they are removed when their extension unloads.

### Coloring a code Language

A code Language is a Language whose `#:parent` is `'prog-mode` (or one of its children, such as
`'racket-mode`): its files open in the code face, with Toggle Comment and the line commands. Rackmac's text
engine colors it with a *colorer* the extension registers for it. The colorer functions are the Code
languages extension's, not `rackmac/api`'s: require `rackmac/ext/code-languages/api` beside `rackmac/api`
(an extension that does so loads after Code languages, and unloads with it):

```racket
(require rackmac/api rackmac/ext/code-languages/api)
(define-mode ini-mode #:label "INI Settings" #:parent 'prog-mode #:files '("*.ini")
  #:locals '((comment-start . ";")))
(register-code-colorer! 'ini-mode (lambda (path) (lexer-colorer ini-lexer)))
```

`register-code-colorer!` takes the Language's name and a function from the file's path (or `#f`) to a
colorer, and covers the Language's children too. Two functions make a colorer:

- `(lexer-colorer lexer [classify])` for a lexer of `racket-lexer`'s shape: it is called with one argument,
  a port, reads one token and returns five values, `(values lexeme type paren start end)`, with positions
  counted from 1 and an `eof` lexeme at the end. Blank space is type `'white-space`. A lexer that takes and
  returns a mode (seven values, as `module-lexer` and a `#lang`'s color lexer do) is not supported: use
  `whole-text-colorer` for such a Language. `classify` takes the lexeme and type and gives a color key or
  `#f`; left out, `token-type-key` colors by type alone (`racket-lexer`'s types and the keys' own names). The
  lexer must carry nothing from one line to the next, so that lexing from the start of any line gives the
  tokens lexing from the top would. That is how only the lines an edit touched are colored again.
- `(whole-text-colorer spans-of)` for a Language whose meaning does carry across lines: `spans-of` takes the
  whole text and returns a list of `(start end key)`, positions from 0. It runs on the whole text after each
  edit, and only what changed is redrawn.

The keys are `'comment`, `'string`, `'constant`, `'keyword`, `'error` and `'heading`, drawn in the theme's
colors; any other key is no color. A colorer runs on a worker thread over a snapshot of the text, so
typing never waits on it: it must read only what it is given and call nothing of Rackmac's. If it raises,
the lines it was coloring lose their colors until a later edit colors them again; the error goes to
Racket's log, not the Activity log. If the function given to `register-code-colorer!` raises, the
Language's files open uncolored and the Activity log says so once. The colorer goes when the extension
unloads.

A code Language with no colorer opens uncolored, and the Activity log says so once. (`define-mode` has no
`#:highlighter` any more: the old editor's coloring function went with it.) `docs/examples/ini-language.rkt` is a complete example.

### Writing an extension

**What an extension is.** An extension is one `.rkt` file, or a folder with a `main.rkt` in it. Rackmac's own
features are extensions too: Markdown, Library, Find, Spelling and the rest each live in `rackmac/ext/`, most as a
folder (`rackmac/ext/find/main.rkt`), Tags and Matters as single files (`rackmac/ext/tags.rkt`). Yours take either
form and sit in your config folder: `~/.config/rackmac` on macOS and Linux, `%APPDATA%\rackmac` on Windows, or the
folder `RACKMAC_HOME` names.

    init.rkt              ; loads first
    ext/my-shout.rkt      ; a single-file extension, named my-shout
    ext/my-tools/         ; a folder extension, named my-tools
      main.rkt            ;   its entry
      helpers.rkt         ;   anything else it needs

The built-in extensions load first. Then `init.rkt`, then each `ext/*.rkt` and `ext/*/main.rkt` in name order. Each
file or folder is its own extension, named without `.rkt`. One that fails is reported in the Activity log and
skipped; the others still load. Write it in `#lang rackmac` (`racket/base` and `rackmac/api` with nothing to
require) or in `#lang racket/base` with `(require rackmac/api)`; both load the same way.

- **Compile-time checks.** Key strings in `define-command` are validated when the file is compiled, so
  `#:keys ("Mod-Bogus")` is a syntax error pointing at that string. `(extension-info #:requires-api N)`
  is checked against the API version (currently 1) at compile time as well.
- **Quiet modules.** Module-level values are not printed (plain `#lang racket/base` would print them).

**What an extension may require.** Every module of `rackmac/` outside `rackmac/ext/` is public, except six that
belong to the app: main, app, eval, smoke, no-front and builtin-extensions. Requiring one of those is refused with an
error that names it, however the path is spelled.

- Any other core module by its own path, such as `rackmac/pasteboard` or `rackmac/command`; the libraries
  `rackmac-markdown`, `rackmac-docx`, `rally` and `rackmac-lens`; and Racket's own libraries.
- You get the app's own instance of each module, never a second copy: a command you register through
  `rackmac/command` is the command the app runs.
- Your own folder's files are yours. A built-in extension's files are refused, except its `api.rkt` (next paragraph).
- `rackmac/api` is the stable part, and its functions are under contracts: prefer it where it has what you need. The
  rest of the core is public but not guarded the same way, and its names may change.
- This is not a security sandbox. Extension code runs with the editor's full privileges, so only load extensions you
  trust.
- `eval-string` comes from `rackmac/api`. `reload-extensions!` and `extension-infos` (one read-only entry per loaded
  extension: its name, path, metadata and counts) come from `rackmac/loader-info`.

**Depending on another extension.** To use another extension's work, require its `api.rkt` and nothing else of its
folder, for example `(require rackmac/ext/library/api)`. That extension must already be loaded: a built-in it depends
on has a lower `load-order` priority than its dependents, and your files load after every built-in. If it is missing,
failed or was left out, yours is not loaded either, and the Activity log says it "needs the extension". When an
extension unloads or reloads, every extension that required its `api.rkt` unloads and reloads with it. If you only
need to be told that something happened (a note opened, a view changed), use a hook or registry instead: your
extension then works with the other one left out. `hook-names` lists the hooks you can add to: the core's, and the
ones loaded extensions declare with `declare-hook!` (`hook-owner` names who runs each). Declare the hooks your own
extension runs the same way, so others can find them. Matters, for instance, requires Markdown's and Library's
`api.rkt`, so leaving Markdown out leaves Matters out.

**Unloading removes what you added.** Everything an extension registers is recorded against it: commands, keys,
menu items, toolbar and context items, hooks, Languages, panels, status segments, bars and tab notes, settings,
colorers, view kinds and engine extensions, among others. Threads, ports and subprocesses it starts while loading
belong to it too. When it unloads, all of it goes, and a built-in command it replaced is restored. A file that fails
partway leaves nothing behind. If you add a new kind of registration in your own code, call `register-undo!`
(`rackmac/owner`, also in `rackmac/services-api`) so it goes with the extension. **Reload Extensions** unloads your
files and loads them again (a reload replaces, it does not duplicate); the built-ins stay loaded. **List Extensions**
shows what each extension registered. Both are in Tools > Extensions and in the command palette (only the palette
when the Text tools built-in is left out).

**Launch points.** Nothing in an extension should start itself when its file loads. Add a function to a launch
point, and the app runs it at the right moment of a real launch. Tests run no launch point.

| Launch point | When it runs |
|---|---|
| `launch-enable` | The built-in extensions have loaded; the window is not made yet. |
| `launch-before-extensions` | Before your `init.rkt` and `ext/` load, so your code wins. |
| `launch-documents-opened` | The files named on the command line are open. Receives their paths. |

```racket
#lang rackmac
(define ticks 0)
(define (start-ticking!) (thread (lambda () (let loop () (sleep 60) (set! ticks (add1 ticks)) (loop)))))
(add-hook! 'launch-enable start-ticking!)
```

Functions on a launch point run as their extension: hooks and threads they add go when it unloads. Within one point
they run in load order, then in the order added. One that raises is logged and skipped, and the launch goes on. An
extension loaded or reloaded after launch runs its functions for the points already passed, with the same arguments;
a function meant only for the real launch returns early when `launch-finished?` (`rackmac/hook`) is true.

**Leaving a built-in out.** Set `RACKMAC_BUILTINS` before starting Rackmac, for example
`RACKMAC_BUILTINS=-find,-spelling racket main.rkt` on macOS and Linux, or
`$env:RACKMAC_BUILTINS="-find,-spelling"; racket main.rkt` in Windows PowerShell.

| Value | Result |
|---|---|
| unset or empty | Every built-in loads. |
| `none` | No built-in loads. The core alone: a window opens with a text file named on the command line, and the app's smoke check inserts text, undoes and saves through the buffer API. There are no menus or commands, so do not expect to work this way: it is for checking the core. |
| `-find,-spelling` | Every built-in except those named. |

A name is the built-in's folder or file name, such as `markdown`, `library` or `base`. An extension that needs a
left-out one is left out too, and logged as left out, not as failed. This works in a checkout and in the macOS
package, `Rackmac.app` (there is no Windows or Linux package yet).

**When a load fails.** A built-in or one of your extensions that raises while loading is reported in the Activity
log and skipped; the others load and the launch goes on. Crash recovery is part of the core, not an extension: on a
launch where a built-in failed or was left out, a backup written in a Language that did not load is kept and not
offered, so the next launch with every built-in loaded can restore it in its own Language; a backup whose Language
is gone for good comes back as plain text, its text intact.

**Markdown's library.** `(require rackmac/ext/markdown/api)` (the Markdown extension's `api.rkt`) gives an extension
the parsed note and what edits it: `parse-document`, every node of the tree (`heading?`, `link?`, `list-item-task`,
`block-start`, ...), `style-runs`, the list and format edits (`toggle-list-edits`, `toggle-task-edits`,
`toggle-emphasis-edits`, ...) with `apply-edits`, the tab's own parse (`current-md-document`), heading keywords,
`link-target-at` and `resolve-link`, and `front-matter-field` and `front-matter-field-edit` for a field of a note's
front matter (`rackmac/ext/matters.rkt` reads and sets `matter:` with them). Its functions are under contracts; the
node readers are plain struct accessors, kept bare because a view calls them hundreds of thousands of times over a
long note. `rackmac-markdown`, the parser library itself, can be required too; this module adds the app's side (the
tab's parse, the edits' contracts). An extension that requires it is left out when Markdown is.

**The text model.** `(require rackmac/text-api)` gives an extension what a view is built from: the immutable text
(`text-length`, `text-ref-string`, `text-offset->line`, ...), change sets and `changes-map-pos`, selections,
decorations (`decoration-mark`, `decoration-replace`, `decoration-widget`, `decoration-line`) and decoration sets,
`state-field` and `decoration-provider`, and the transaction vocabulary (effects, annotations, `make-transaction`,
`apply-transaction`, the undo tree's reads). A struct's constructors are under contracts and its readers bare, as in
Markdown's `api.rkt`. `editor-state?`, `editor-state-length`, `transaction?` and `state-field?` come from
`rackmac/api`.

**The app's services.** `(require rackmac/services-api)` gives an extension what features share from the shell: the
platform (`mac?`, `windows?`, `config-dir`), `report-error!` and `run-command/safe`, the mode readers (`mode-chain`,
`find-mode`, `mode-for-path`, `mode-display-name`), file bytes (`decode-file`, `encode-text`, `safe-write-bytes!`),
tab lookups (`find-buffer-by-path`, `visible-buffers`, `buffer-text`, `reload-buffer!`, ...), the preferences store
(`store-ref`, `store-set!`) and the extension handles (`make-extension`, `unload-extension!`, `register-undo!`).
Functions are under contracts; setters of the shell's globals are not exported.

**Drawing inside a note** (text engine, old core; the new design is `docs/PRESENTATIONS.md` §9.2). A *decoration* is a range of the text with a
spec, a list headed by a kind's name. A **replace kind** draws in place of its range (a checkbox drawn over `[ ]`); a
**widget kind** draws a block below the row holding its position (a picture's preview). The text stays the text:
Copy and Save see `[ ]`, not the drawing. A document's state carries the decorations: an **engine field**
(`make-engine-field`, a value kept up to date on every edit) and an **engine provider** (`make-engine-provider`,
the decorations read from the state), registered for a document kind with `register-engine-extension!`.
`register-style-source!` tells the view what your provider never holds, so typing does not sweep it.
A kind draws with `g` and the drawing words (`fill-rect!`, `fill-rounded-rect!`, `stroke-line!`,
`stroke-rounded-rect!`, `draw-text!`, `make-path` and `fill-path!`, `call-with-clip`, `draw-image-scaled!`) in
colors from `theme-token`, so it follows light and dark. **Draw only inside the box `(x y w h)` the view gives
you**: the rule is not enforced, but nothing else is yours. `ctx` holds `'font`, `'resource-dir` (the note's
folder), and while painting `'ink` and `'quiet`. A click on a replaced range calls `#:click` with the tab, the
spec and the range. It returns edits `(list from to string)`, applied as one undo step. Command-click and the
pointer over the text reach `add-view-command-click-handler!` and `add-view-hover-handler!`, also with the tab.
All of it goes when the extension unloads, and every open note shows the change at once. A procedure that
fails or is slow is named in the Activity log and skipped. A box over every "TODO" in a Markdown note:

```racket
#lang racket/base
(require rackmac/api rackmac/text-api)
(define (todos s)                       ; one replace decoration per "TODO"
  (decoration-set (for/list ([m (regexp-match-positions* #rx"TODO" (text->string (editor-state-text s)))])
                    (decoration-replace (car m) (cdr m) (list 'todo-box)))))
(register-replace-kind! 'todo-box
  #:width (lambda (spec font) 44)
  #:draw (lambda (g spec x y w h ctx)
           (fill-rounded-rect! g (theme-token 'warning) x (+ y 2) (- w 4) (- h 4) 4)
           (draw-text! g "TODO" (+ x 6) (+ y 3) (hash-ref ctx 'font) (theme-token 'surface)))
  #:click (lambda (tab spec from to) (list (list from to "DONE"))))
(register-style-source! 'todos 'none #:kinds '(replace))
(define todo-field (make-engine-field 'todos #:init todos #:update (lambda (v tr s) (todos s))))
(register-engine-extension! 'markdown 'todos
  (list todo-field (make-engine-provider 'todos (lambda (s) (state-field-ref s todo-field))))
  #:priority 300)
```

(This reads the whole note on every edit, which is fine for an example. A real extension reads again only what
an edit touched: `structure-last-report` and `structure-report-ranges` say where.)

Known limits: live-evaluated code (`Mod-Enter`) is not tracked as an extension, and the rules on what may be required
apply to `require` while an extension loads, not to code that runs later.

### What changed, for an extension written before

Rackmac's own features moved out of the core into extensions under `rackmac/ext/`. If you wrote an `init.rkt` or an
`ext/` file before that, check these:

- **Markdown's door moved.** `rackmac/markdown-api` is gone: require `rackmac/ext/markdown/api` instead.
- **Code colouring is the Code languages extension's.** `register-code-colorer!`, `lexer-colorer`,
  `whole-text-colorer` and `token-type-key` no longer come from `rackmac/api`: require
  `rackmac/ext/code-languages/api` beside it (see "Coloring a code Language" above).
- **The Library's index is the Library extension's.** `library-folders`, the `library-index-*` queries and
  `new-note!` no longer come from `rackmac/api`: require `rackmac/ext/library/api`.
- **The core is public.** Any module of `rackmac/` outside `rackmac/ext/` may be required, except the six private
  ones; so may `rackmac-markdown` and `rally/rally-text` directly. Before, only `rackmac/api`, `rackmac/text-api`,
  `rackmac/services-api` and a few doors were allowed.
- **New loader functions.** `reload-extensions!` and `extension-infos` come from `rackmac/loader-info`. The loader
  module itself is private: use `eval-string` from `rackmac/api`.
- **Folders.** Your `ext/` folder may hold folder extensions (a folder with `main.rkt`) beside single files.
- **Reload Init File is now Reload Extensions.** Its old name is still one of its aliases in the palette.
- **Markdown's editing rules follow the document.** A structure provider on a plain-text tab no longer gets
  Markdown's list, format and delete behaviour; only a Markdown note does.
- **Launch points.** A built-in no longer starts its timers and watchers when its file loads but from a launch
  point; an extension that needs one running does the same (above).

## Architecture (for developers)

Rackmac is a small core and a set of extensions. The core is what every document needs whatever its format, and
what must work with every extension left out: open a window, show a document, type, undo, save, back up, quit and
load extensions. Every feature that knows one format, or that a person could switch off and still have an editor, is
an extension in `rackmac/ext/`, loaded by the same loader as a person's own: Base (the menus' everyday commands, the
shortcuts and toolbar files), Session and file changes, Library, Code languages, Markdown, Find, Spelling, Tables,
Docling, Word, Comments, Text tools, Clipboard history, Templates, Export, Publishing, Matters and Tags.
[docs/DEVELOPMENT.md](docs/DEVELOPMENT.md) has the rules and the checks that keep it that way.

The core borrows a handful of proven editor ideas, implemented fresh in Racket, not inherited code:

| Idea | Where |
|---|---|
| Everything is a command; menus, palette and keys all read one registry | `rackmac/command.rkt`, `rackmac/menu-registry.rkt` |
| Layered keymaps: a Language's keys over the global ones; key chords | `rackmac/keymap.rkt`, `rackmac/input.rkt` |
| Languages (modes) with inheritance, per-document settings, hooks | `rackmac/mode.rkt`, `rackmac/hook.rkt`, `rackmac/buffer.rkt` |
| A live extension language, with ownership and unloading | `rackmac/eval.rkt`, `rackmac/owner.rkt`, `rackmac/api.rkt`, `rackmac/lang/` |
| Its own text engine: an immutable rope, change sets, an undo tree and decorations, drawn by its own view | `rally/rally-text/`, `rackmac/text-engine/` |
| Self-documenting: every command has a title, help and aliases; a searchable shortcut list | `rackmac/command.rkt`, `rackmac/ui/palette.rkt` |

Several of these ideas (the command registry, layered keymaps, per-document state, a live extension language) trace
back to Emacs, reimplemented here for a desktop UI with office-style vocabulary and shortcuts throughout; nothing in
the product names Emacs or uses its terms, and no Emacs compatibility preset is planned.

## Shortcuts

Defaults follow macOS, Windows, Microsoft Office and Chrome conventions (see `tests/shortcuts-test.rkt`,
which also rejects Emacs-style key sequences, Option+letter on macOS, Ctrl+Alt+letter on Windows and
OS-reserved keys). This table is generated from the command registry; the command palette lists
everything, including commands without a shortcut.

| Menu | Command | macOS | Windows and Linux |
|---|---|---|---|
| File | New Note | ⌘N, ⌘T | Ctrl+N, Ctrl+T |
| File | Open… | ⌘O | Ctrl+O |
| File | Quick Open… | ⇧⌘O | Ctrl+Shift+O |
| File | Quick Capture… | ⇧⌘I | Ctrl+Shift+I |
| File | Close Tab | ⌘W | Ctrl+W, Ctrl+F4 |
| File | Reopen Closed Tab | ⇧⌘T | Ctrl+Shift+T |
| File | Save | ⌘S | Ctrl+S |
| File | Save As… | ⇧⌘S | Ctrl+Shift+S, F12 |
| File | Print… | ⌘P | Ctrl+P |
| File | Next Tab | ⌃⇥, ⌥⌘→, ⇧⌘] | Ctrl+Tab, Ctrl+PgDn |
| File | Previous Tab | ⌃⇧⇥, ⌥⌘←, ⇧⌘[ | Ctrl+Shift+Tab, Ctrl+PgUp |
| File | Settings… | ⌘, | Ctrl+, |
| File | Quit | ⌘Q | Alt+F4 |
| Edit | Undo | ⌘Z | Ctrl+Z |
| Edit | Redo | ⇧⌘Z | Ctrl+Y, Ctrl+Shift+Z |
| Edit | Repeat | F4, ⌘Y | F4 |
| Edit | Cut | ⌘X | Ctrl+X |
| Edit | Copy | ⌘C | Ctrl+C |
| Edit | Paste | ⌘V | Ctrl+V |
| Edit | Select All | ⌘A | Ctrl+A |
| Edit | Select Line | ⌘L | Ctrl+L |
| Edit | Find… | ⌘F | Ctrl+F |
| Edit | Find and Replace… | ⌥⌘F | Ctrl+H |
| Edit | Find Next | ⌘G | F3 |
| Edit | Find Previous | ⇧⌘G | Shift+F3 |
| Edit | Go to Line… | ⌃G | Ctrl+G |
| Edit | Search Library… | ⇧⌘F | Ctrl+Shift+F |
| Edit | Insert Date | ⌃⇧D | Alt+Shift+D |
| Edit | Toggle Comment | ⌘/ | Ctrl+/ |
| Edit | Duplicate Line | ⇧⌘D | Ctrl+Shift+D |
| Edit | Delete Line | ⇧⌘K | Ctrl+Shift+K |
| Edit | Move Line Up | ⌥↑ | Alt+Up |
| Edit | Move Line Down | ⌥↓ | Alt+Down |
| Edit | Indent Lines | ⌘] | Ctrl+] |
| Edit | Outdent Lines | ⌘[, ⇧⇥ | Ctrl+[, Shift+Tab |
| Format | Bold | ⌘B | Ctrl+B |
| Format | Italic | ⌘I | Ctrl+I |
| Format | Inline Code | ⇧⌘C | Ctrl+Shift+C |
| Format | Insert Link… | ⌘K | Ctrl+K |
| Format | Heading 1 | ⌥⌘1 | — |
| Format | Heading 2 | ⌥⌘2 | — |
| Format | Heading 3 | ⌥⌘3 | — |
| Format | Body Text | ⌥⌘0 | — |
| Format | Bulleted List | ⇧⌘8 | Ctrl+Shift+8 |
| Format | Numbered List | ⇧⌘7 | Ctrl+Shift+7 |
| Format | Checklist | ⇧⌘L | Ctrl+Shift+L |
| Format | Quote | ⇧⌘9 | Ctrl+Shift+9 |
| Format | Mark Done | ⇧⌘U | Ctrl+Shift+U |
| Format | Underline | ⌘U | Ctrl+U |
| Format | Center | ⌘E | Ctrl+E |
| Format | Align Right | ⌘R | Ctrl+R |
| Format | Justify | ⌘J | Ctrl+J |
| View | Zoom In | ⌘=, ⇧⌘= | Ctrl+=, Ctrl+Shift+= |
| View | Zoom Out | ⌘- | Ctrl+- |
| View | Actual Size | ⌘0 | Ctrl+0 |
| View | Show Library | ⌥⌘S | — |
| View | Show Markdown Source | ⌥⌘U | — |
| View | Word Wrap | — | Alt+Z |
| View | Collapse Section | ⌥⌘[ | — |
| View | Expand Section | ⌥⌘] | — |
| View | Toggle Full Screen | ⌃⌘F | F11 |
| View | Command Palette… | ⇧⌘P | Ctrl+Shift+P, Alt+Q |
| Tools | Run Selection | ⌘↩ | Ctrl+Enter |
| Tools | Run Document | ⇧⌘↩ | Ctrl+Shift+Enter |
| Help | Keyboard Shortcuts | — | F1 |
| Editing | Insert Indent | ⇥ | Tab |
| Editing | Newline and Indent | ↩ | Enter |
| Editing | Word Left | ⌥← | Ctrl+Left |
| Editing | Word Right | ⌥→ | Ctrl+Right |
| Editing | Line Start | HOME, ⌘← | Home |
| Editing | Line End | END, ⌘→ | End |
| Editing | Document Start | ⌘↑ | Ctrl+Home |
| Editing | Document End | ⌘↓ | Ctrl+End |
| Editing | Page Up | PgUp | PgUp |
| Editing | Page Down | PgDn | PgDn |
| Editing | Delete Word Back | ⌥⌫ | Ctrl+Backspace |
| Editing | Delete Word Forward | ⌥⌦ | Ctrl+Delete |
| Editing | Delete to Line Start | ⌘⌫ | — |
| Editing | Go to Tab 1 | ⌘1 | Ctrl+1 |
| Editing | Go to Tab 2 | ⌘2 | Ctrl+2 |
| Editing | Go to Tab 3 | ⌘3 | Ctrl+3 |
| Editing | Go to Tab 4 | ⌘4 | Ctrl+4 |
| Editing | Go to Tab 5 | ⌘5 | Ctrl+5 |
| Editing | Go to Tab 6 | ⌘6 | Ctrl+6 |
| Editing | Go to Tab 7 | ⌘7 | Ctrl+7 |
| Editing | Go to Tab 8 | ⌘8 | Ctrl+8 |
| Editing | Go to Last Tab | ⌘9 | Ctrl+9 |
| Editing | Next Expression | ⌃⌥→ | Ctrl+Alt+Right |
| Editing | Previous Expression | ⌃⌥← | Ctrl+Alt+Left |
| Editing | Up to Enclosing Form | ⌃⌥↑ | Ctrl+Alt+Up |
| Editing | Select Expression | ⌃⌥Space | Ctrl+Alt+Space |
| Editing | Track Changes | ⇧⌘E | Ctrl+Shift+E |

Native macOS text navigation (Ctrl+A/E/K/F/B/N/P) is left alone on Mac. On Windows and Linux, unbound
Ctrl/Alt combinations do nothing rather than falling into Racket's built-in Emacs bindings.

## Built vs. deferred

Built: buffers, tabs, find/replace bar, command palette, quick open, menus generated from command
metadata, modes (text, prog, Racket, Markdown) with syntax coloring, hooks, init file, live eval,
light/dark theme, zoom, CRLF-preserving file I/O, describe-key and keybinding listings, a clickable
status bar (position, word/selection count, encoding, line ending, Language, zoom).

Docling documents: a `.json` file that Docling wrote (`"schema_name":
"DoclingDocument"` as its first key) opens as a "Docling Document", shown as the page it describes
and nothing more: titles and section headers, paragraphs with Docling's formatting flags and links,
lists with their stored markers, tables as a grid with merged cells, pictures from their embedded
images, page headers and footers dimmed, comments in the Comments panel (read-only for now), a "Page n" line
where the source page changes, and each block's Docling label in the left margin. Save, Save As
and recovery write the JSON back byte for byte (`rackmac/ext/docling/model/json.rkt` keeps key order and
number spellings; every ground-truth file in Docling's own repository round-trips). The text of a
paragraph can be edited in place: typing, deleting, pasting and undo change only that item's `text`
and `orig` in the saved file (`rackmac/ext/docling/model/sync.rkt`). Enter splits an item in two of the same label
(the new one takes the first's children), Backspace at a paragraph's start joins it to the one before when
both are the same kind of text, Paragraph Type (Paragraph menu: Title, Heading 1–6, Text, List Item, Code, Formula,
Caption, Footnote, Checkbox) changes the label, ⌥↑ and ⌥↓ move a paragraph with what is under it, and Move
to Furniture / Move to Body change its layer; each is one undo step. A new list item gets the next marker in
the pattern of the one before it, and nothing renumbers until Renumber List. Show Source Page opens a window
that follows the cursor and outlines the paragraph's box on the page it came from; File > Open with Docling…
(only when the `docling` command is installed) converts a PDF, Word or other file beside itself and opens it.
Tables, pictures, comments and the joining spaces between runs are not editable yet. A schema newer than Rackmac reads opens read-only. Bold, Italic, Strikethrough, Underline, Superscript, Subscript and Insert Link apply to whole words (Docling joins
runs with a space) as one undo step; Show JSON (⌥⌘U) shows the document's JSON, read-only; the Outline lists
titles and section headers. A Paragraph menu and a toolbar group appear on Docling pages only. Show Block
Labels and Show Page Headers and Footers are in the command palette. Code: the Docling extension, `rackmac/ext/docling/`.

Deferred (in DESIGN.md, not built): Rackorg (Org-compatible mode), multiple cursors (the text model holds several
selections; no command makes them yet), tree-sitter, LSP, a line-number gutter, and everything in the
legal-workspace section (PDF/Word/Outlook integrations).

**Platforms.** The goal: macOS, Windows and Linux are equal targets. The fact: today Rackmac is built and tested
on macOS. Linux has a non-gating CI run (the tests under a virtual display; it reports and does not block a merge).
Windows is untested. Hardening item 12 adds gating Windows and Linux jobs. The code switches no built-in off by
system; the table below says what the ones that use a macOS service do elsewhere, as read from the code and its tests, not as seen on those systems.
Packages: only the macOS one (`Rackmac.app`, `tools/build-mac-app.rkt`) is built; the Windows and Linux packages are
not built yet, so on those two run Rackmac from a checkout (`racket main.rkt`). Each module that uses a macOS service
is listed in `tests/platform-lint-test.rkt` with its fallback; opening a link has a path on all three in the code and is not listed:

| What | On macOS | On Windows and Linux today |
|---|---|---|
| Word documents (`.docx`), Word built-in | shown and edited with their formatting | the tab says "Word documents can be shown on macOS only for now." |
| Tables (`.csv`, `.tsv`, `.tab`), Tables built-in | shown as a grid | the tab says "Tables can be shown on macOS only for now." Pipe tables in a Markdown note work everywhere |
| Spelling built-in | misspelled words are underlined (the system's checker) | no word is marked: there is no checker yet |
| Pasting a spreadsheet range, Tables built-in (core pasteboard) | a copied range of cells becomes a Markdown table | the plain text is pasted |
| Light or dark (core) | follows the system, and the window's own look changes with it | chosen from the system's panel colour at launch, or `RACKMAC_THEME` |
| Toolbar (core) | buttons carry the system tooltip and accessibility label | the same buttons, without those two |
| PDF export, Export built-in | paper size from the system's region | from `LC_PAPER`, `LC_ALL` or `LANG`, else the setting |
| Reveal an export in Finder, Export built-in | Finder shows the exported file | nothing is revealed |
| Move to Trash in the Library sidebar, Library built-in | the item goes to the Trash | Rackmac asks to delete it permanently instead |
| Crash recovery (core) | a backup another running Rackmac still keeps is not offered | Linux as macOS; on Windows every backup is offered |
| Scribble builds, Publishing built-in | a build worker's memory is limited | Linux as macOS; on Windows the limit is not checked |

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
