# Live input tests (opt-in)

`live-driver.rkt` launches the **real** Rackmac and drives it with **real** macOS input:
keystrokes and clicks through System Events (`osascript`), the clipboard through `pbcopy`.
It is the only test that covers the OS → window → editor canvas step (issue #283). Every
other GUI test delivers `key-event%`s straight to the canvas (`tests/window-test.rkt`,
`tests/workflow-test.rkt`); from the canvas's `on-char` down, both run the same code.

It is never part of `raco test tests`: without `RACKMAC_LIVE=1` the file's `test` submodule
prints one "skipped" line. It takes over the keyboard and mouse for about a minute.

## Run it

    RACKMAC_LIVE=1 racket tests/live/live-driver.rkt                       # racket main.rkt
    RACKMAC_LIVE=1 RACKMAC_LIVE_APP=dist/Rackmac.app racket tests/live/live-driver.rkt
    RACKMAC_LIVE=1 RACKMAC_LIVE_OUT=/tmp/live-out racket tests/live/live-driver.rkt   # screenshots here

What happens: a banner, the app starts with a throwaway `RACKMAC_HOME` (one Library folder,
autosave off, `RACKMAC_KEYLOG=1`, `RACKMAC_NO_FRONT` unset) on a pre-created `live.md`, a
5-second countdown, then the scenarios. At the end the app is killed by pid, your clipboard
text is put back, and a PASS/FAIL/SKIP table is printed. Exit 0 all passed, 1 failures,
2 refused to run, 3 stopped for lack of Accessibility permission.

Verification is by effect, never by pixels: the file `⌘S` wrote, the window title System
Events reports, sheets and windows it can see, and the keylog the app writes to stderr
(`<home>/keylog.txt`): one `KEY ...` line per key event the editor received, one
`CMD <name>` per command that ran, from a key, a menu item, the palette or a button
(`rackmac/input.rkt`). Screenshots (`screencapture -R` of the window's frame) are for a
person to look at afterwards.

## Scenarios

| Scenario | Verified by |
|---|---|
| launch; the title names the document; the app is frontmost after activate | System Events |
| type a sentence | one `KEY` line per character (no `release`s) |
| ⌘S | the file on disk, `CMD save` |
| ⌥⇧← then ⌘B | file has `**OS**` |
| ⌘Z, ⇧⌘Z | file without, then with, the markers |
| ⇧⌘P, type "zoom in", Return | a "Command Palette" window, then `CMD zoom-in` and `CMD command-palette` |
| ⌘F, Escape | `CMD find` |
| ⌘N, ⌘W | `CMD new-note`, title "Untitled 1.md", then `CMD close-tab`, title back |
| View > Zoom Out clicked in the menu bar | `CMD zoom-out` (menu item labels carry the shortcut text, so the item is found by prefix) |
| ⌘, then the sheet's Close button | a sheet with buttons (Edit as Code, Close), then `CMD open-settings` once it closed |
| ⌥⌘S twice | `CMD toggle-library` |
| End, ⌘→, ⌘↓, ⌥→ | which navigation keys produce a `CMD` at all (a probe, see findings) |
| `pbcopy`, ⌘V, ⌘S | the file has the pasted text |
| click a Library item | **SKIP**: the sidebar lists are painted canvases with no accessibility rows; a blind click cannot be verified |
| mouse drag selection | **SKIP**: System Events has no drag (`click at` only); needs `cliclick` or a CGEvent helper, neither installed. Covered in-process by `tests/workflow-test.rkt` |

## Safety rules (enforced in the driver)

1. **Frontmost check before every keystroke and click.** `ensure-front!` reads the frontmost
   process's unix id from System Events; if it is not the pid this run launched it activates
   it once, re-reads, and otherwise raises an abort that stops the whole run: nothing is ever
   typed into another app.
2. **Only the launched process is touched.** It is killed by pid in a `dynamic-wind` post
   thunk, on success, failure and Ctrl-C. Nothing else is activated, quit or clicked (menu and
   button clicks are addressed to that process by pid).
3. **Throwaway files only.** A fresh `RACKMAC_HOME` under the temp dir, the note inside it;
   `~/.config/rackmac`, `~/Documents` and the repository are never written. The clipboard's text
   is read with `pbpaste` first and put back with `pbcopy` (text flavor only: an image or rich
   clipboard is not preserved; copy something plain first if that matters).
4. **Announced and short.** Banner, 5-second countdown before the first input, polling with
   timeouts instead of sleeps; a full run is 30–70 s.
5. **Accessibility permission is detected, never bypassed.** An osascript failure mentioning
   assistive access (errors 1002 / -1719 / -25211) stops the run with instructions naming the
   `.app` bundles up this process's parent chain (the terminal or the Claude app hosting it) to
   enable under System Settings > Privacy & Security > Accessibility. Everything that needs no
   input (launch, window, title, keylog, screenshot) still runs first.

## Findings: why the earlier attempt (#283) saw no dispatch

Three runs on 2026-10-11 (macOS, Racket 9.3, `racket main.rkt` from a worktree, keystrokes
from System Events). Plain typing and every ⌘-letter shortcut reached the editor from the
first run; what did not, and why:

1. **Every ⇧⌘ and ⌥⌘ shortcut was dead in the live window** (⇧⌘Z, ⇧⌘P, ⌥⌘S...) while the
   synthetic tests passed. The keylog shows why. A real key event with Command held carries
   its "other" key codes from gui-lib's keyboard-layout translation with Command still down
   (`gui-lib/mred/private/wx/cocoa/window.rkt`, `alternative`), which yields ASCII control
   characters: ⇧⌘Z arrives as `code=#\z shift=#t meta=#t other-shift=#\u001A`, ⌥⌘S as
   `code=#\ß alt=#t meta=#t other-altgr=#\u0013` (Option+s is ß on a US layout). `event->key`
   preferred the other-shift / other-altgr code, downcased a control character, and found
   nothing bound. Synthetic events in tests set those slots to letters (`#\d` for ⇧⌘D), so
   they never showed it. The mechanism, probed directly against gui-lib's `key-translate`:
   `window.rkt` shifts the Cocoa modifier flags right by 8 to make Carbon ones, and Command's
   bit (1<<20) lands on Carbon's Control bit (1<<12), so every "other" code is computed as if
   Control were held (`z` → 0x1A, `[` → 0x1B, `]` → 0x1D, `-` → 0x1F). The same path serves a
   physical keyboard. Fixed in `rackmac/input.rkt` (`usable-other-code`, applied only while
   Command is down: ^A..^Z is the letter, ^[ ^\ ^] ^^ ^_ the key below it, anything else no
   code; without Command the codes pass through unchanged, since a real Shift+Tab carries
   `#\tab` there and must still outdent). Run 3 confirms ⇧⌘Z, ⇧⌘P and ⌥⌘S live;
   `tests/workflow-test.rkt` replays the recorded events (and Shift+Tab, ⇧⌘[, ⇧⌘]) through the
   canvas. Not yet pressed live: Shift+Tab, ⇧⌘[ / ⇧⌘].
2. **`RACKMAC_NO_FRONT=1` is the most likely cause of "no dispatch at all".** docs/DEVELOPMENT.md
   told maintainers to launch visual checks with it; `rackmac/no-front.rkt` registers
   `Racket-GUI-no-front`, so the window never becomes frontmost, and System Events keystrokes go
   to whatever is. The driver unsets it and activates the process by pid; with that, keys
   arrive. (The driver cannot prove this is what happened in the earlier attempt, only that
   with the flag off and the shortcut fix in place everything else dispatches.)
3. **The native menu bar does not consume shortcuts.** `frame.rkt` gives menu items no key
   equivalents (`get-shortcut` is #f; the shortcut text is part of the label, pinned by
   `tests/workflow-test.rkt`), so ⌘S reaches the canvas, not the menu. The View menu's item
   names as System Events reads them are e.g. "Zoom Out    ⌘-".
4. **The canvas has focus on launch** when a document is opened from the command line
   (`show-buffer!` focuses it, `focus-editor!` again after `show`): the very first keystrokes
   were logged. With the start screen up instead, keys go to the start panel, which dispatches
   shortcuts itself (`library/start-screen.rkt`'s `shortcut!`); not exercised here.
5. **`special-option-key` does not matter**: it is off, so ⌥ combos arrive as the Option
   character (ß) with the plain letter recoverable from the other code; see 1.
6. **Showing the Library moves keyboard focus into the sidebar.** In runs 3 and 4, after ⌥⌘S
   had shown the Library, End, ⌘→, ⌘↓ and ⌥→ produced no `KEY` line while ⌘V still pasted. Not a
   lost key: `toggle-library` focuses the sidebar's filter field when it shows the panel
   (`library/sidebar.rkt`), whose `on-subwindow-char` still dispatches ⌘-keys to the current
   document but lets plain keys and arrows go to the field. Escape there hands focus back
   (run 5: all four navigation keys ran their commands). Worth knowing for anyone writing a
   live scenario: focus is state, and a step can move it.
7. **Dialogs**: `dialog%` with a parent is a sheet of the main window to System Events
   (Settings: `sheet 1 of window 1`, buttons "Edit as Code", "Close"); the palette, which places
   itself, is a second top-level window named "Command Palette". The Settings sheet is taller
   than the window (#430) but its Close button still takes an accessibility click.
