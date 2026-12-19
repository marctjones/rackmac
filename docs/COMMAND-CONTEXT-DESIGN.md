# A command edits the tab it started in (CONTEXT, written 2026-12-19)

_Piece CONTEXT of `docs/PLAN-2026-12-18-BEYOND-EMACS.md` (§4 wave 8's row, §10's brief). Read on `main` at `da839df`.
It finishes PLAN-2026-12-13 §2.5 item 4 for commands, and it is the "later" that TEXT-ENGINE-DESIGN §5.1 point 1
left for `call-with-current-view`. Nothing here changes what a person sees._

**Decided (wave 6's lead, 2026-12-19): one setter, with the event dispatcher and the chrome hooks stepping out.**
This replaces the brief's two setters and behaves the same for a person, as the brief's point 1 allowed ("if the
code shows a simpler way, say so"):
- `set-current-buffer!` and `current-buffer` keep their names and meaning. There is no focus-only setter or reader.
- `frame.rkt` installs an `event-dispatch-handler` once, with the first window, and chains to the one before. Every
  event it dispatches runs outside any command (`call-outside-command`). The frame's chrome hooks do the same
  (`add-chrome-hook!`, §2).
- A command an event starts while another waits is a top-level one of its own (the lead's yes to question 2).
- The lead's conditions are folded in below: (a) the dispatcher's cost, §8; (b) dialogs and the palette's answers,
  §2a; (c) this paragraph; (d) the chrome hooks named, §2; (e) the close box while a command waits on a dialog, §8.

## 0. The checks this rests on (two `racket/gui` scripts, 2026-12-19)

**The lead's check, rerun:** a modal `dialog%` closed by a timer, inside a `parameterize`.

| What ran | Saw |
|---|---|
| a callback queued, and a `timer%` set, **before** the `parameterize`, run during the dialog's `yield` | the inner value |
| a timer made inside, firing while the dialog is up | the inner value |
| a callback queued inside, run after the body returned | the **outer** value |
| a thread made inside, reading after the body returned | the **inner** value, for good |
| the same thread reading a box bound inside and emptied when the body returned | `#f` |

The lead's finding holds. Anything the event loop runs while a command waits (a dialog, the palette, a `yield`)
runs inside the command's dynamic extent. A thread keeps what it was made with, so the context must be a box that
is emptied when the command returns.

**A new check: `event-dispatch-handler`.** Racket calls this parameter's handler to dispatch every event. Install
one that wraps the original in `(parameterize ([p 'stepped-out]) ...)`. Then a timer firing in the modal dialog,
a callback queued before it, and a callback queued and run by a bare `yield` all saw `'stepped-out`, while the
body, after the dialog and the `yield`, still saw its own value. **So there is one place where everything the
event loop runs during a command can be told apart from the command's own code.**

Also seen: with the modal dialog up, the two other frames still answered `is-enabled?` with `#t`. Whether a real
click reaches them was not checked, so nothing below relies on modality.

## 1. Telling the command from the person: the event loop steps out (changes the lead's reading)

The lead's reading has two setters. `set-current-buffer!` is for the command's own switch. A new focus-only setter
is for the frame's focus paths, and a focus-only reader is for the chrome. **The code allows something simpler, and
this note proposes it instead.** Keep one setter and one reader, and **step out of any running command at the event
dispatcher**:

- `command.rkt` gets `(call-outside-command thunk)`. It binds no context, and `inside-command?`,
  `inside-recorded-command?` and `current-answers` all to `#f`. The thunk is then not part of any command: its
  `current-buffer` is the focused tab, its `set-current-buffer!` moves focus only, and a command it runs is an
  outermost one, with its own context, hooks, cancel handler and recording.
- `frame.rkt`, once, when the first window is made, installs an `event-dispatch-handler` that runs the original
  under `call-outside-command`. Every event takes this path: a tab click, the close box, a drop, a window coming
  forward, a key, a timer, a queued callback (a Docling conversion finishing), and, I expect, Finder's Open With.
  The last is not checked; neither is whether macOS paints go through the dispatcher.

Why this is simpler, and covers more than two setters:

- **The whole cascade follows the focus.** A tab click runs `set-current-buffer!`. That runs
  `'current-buffer-changed`, and its handlers read `current-buffer`. Those handlers are the frame's and every other
  module's: the status bar's segments, the toolbar, every command's `#:when` the toolbar asks. With a focus-only
  setter, each of them would still answer the command's tab while it waits, unless each switched to a focus-only
  reader, and most are in files this piece does not own. Stepping out at the dispatcher fixes all of them with no
  change to them.
- **A command the person starts while another waits gets the tab they chose.** The close box does
  `(set-current-buffer! b) (run-command/safe 'close-tab)`. Today that Close Tab would run as a nested command of the
  waiting one. With a focus-only setter it would share that command's context and close the wrong tab. Outside the
  command it captures `b`.
- **No edits at the 46 call sites, and none outside Owns.** The `set-current-buffer!` calls (§7) are of two kinds.
  Either they are the command's own switch, or they come through the event loop and so step out by themselves. That
  includes the two outside Owns that would otherwise need a change: `app.rkt`'s Finder handler and
  `docling-open.rkt`'s `finish!`.

`set-current-buffer!` keeps its name and its meaning in code. It moves focus and, inside a command, the command's
tab too. A hook that calls it is the command's own code, so it carries the command (the row says "from a hook"). The
row's test is read as: focus moves **the event loop's way** while a command runs, and the edit lands in the first
tab.

**What changes beyond `current-buffer`:** a command started by an event while another waits stops being nested in
it. It runs its own `before-command` and `after-command`, has its own cancel handler, is recorded as a step of its
own, and Repeat may keep it. The one such command in the code is Settings' "Customize with Code" button
(`ui/settings-dialog.rkt:126`, inside Open Settings' dialog). On the Mac, Quit, About and Settings from the app menu
(`app.rkt` 75, 79, 80) also count, if they arrive during a dialog. The palette and Keyboard Shortcuts run their pick
after their dialog returns, from their body, so the pick stays nested (`ui/palette.rkt:73`, `commands.rkt:1122`).
**Is this change acceptable?** If not, `call-outside-command` can leave `inside-command?` and the other two alone
and change only the context.

## 2. The readers, and what runs in the command's context

- `(current-buffer)`: the command's tab while a command runs, else the focused tab (today's code, placeholder
  included). Code outside a command sees no change. No focus-only reader is added.
- **Everything `run-command` does runs in the context:** the asking (`fill-arguments`), `before-command`, the
  recorder's ask, the body and its wraps, the recorder's commit, `note-recent!`, `after-command`, and the cancel
  handler's `after-command`. Repeat's recorder reads the document in its ask (`document-now`), inside the context,
  and keeps it for the commit. So it sees the command's document both times (`repeat-test`).
- **The frame's chrome hooks step out too.** Some hooks are fired by the command itself, not by an event:
  `after-command`, and a `mode-changed` or `current-buffer-changed` its body causes. Those run inside the context.
  After a focus move during the command, the frame's handlers would then draw the command's tab. So the handlers
  `make-main-frame` adds also run under `call-outside-command`, through one local helper (`add-chrome-hook!`). That
  covers every `add-hook!` call in `make-main-frame`: 26 calls, three of them loops (lead's d).
  - the tab strip, the start screen and the views: `buffers-changed` (3);
  - the tab strip, the shown tab, the status bar, the banner and the toolbar's mode: `current-buffer-changed` (4);
  - the banner: `external-change-changed`;
  - the tab strip and the status bar: `buffer-modified-changed`;
  - the status bar: `status-changed`, `mode-changed`, `markdown-view-changed`, `status-segments-changed`,
    `text-changed`, `echo`;
  - the menus: `command-registered` and `mode-changed`;
  - the menus' shape, then the toolbar's mode (one loop each): `after-command`, `markdown-view-changed`,
    `read-only-changed`, `window-activated`;
  - the toolbar's lit buttons (one loop): `after-command`, `status-changed`, `buffer-modified-changed`,
    `current-buffer-changed`, `read-only-changed`, `markdown-view-changed`, `window-activated`; also
    `keyboard-focus-changed`;
  - the toolbar's mode: `mode-changed`;
  - `focus-editor`;
  - every window's canvas, status bar and toolbar: `theme-changed` (2) and `toolbar-changed`. After the command, the tab strip, the shown tab, the title, the banner, the status bar,
  the toolbar and the menus' shape show the focus. When no focus move happened, focus and context are the same tab,
  so nothing changes.

## 2a. Dialogs a command opens, and the palette's answers (lead's b)

The callbacks of a dialog's controls are events, so they now step out. They read the focused tab and see no
`current-answers`. A search of every `dialog%`, `get-file`, `put-file`, `message-box` and `get-text-from-user` in
`rackmac/` finds no dialog callback that reads the tab **directly**: no `current-buffer`, `current-document`,
`(t)` or `(d)` in their code. Callbacks that call into feature code (a panel's or the picker's actions, given by the
feature that opens it) may reach a seam function that defaults to `(current-buffer)`. Those were not checked one by
one; they now get the focus.

- The palette's stages (`ui/palette.rkt`): the first stage's items are built in `fill-arguments`, inside the
  command. A later stage's are built in `next`, from the field's key callback, so outside it. No item list reads
  the tab: `ask-choice`'s lists are the matters, the Library's folders and the toolbar's commands, and `ask-note`'s
  is the Library's notes. The selection (`the-selection`) is read in `fill-arguments`, inside the command.
- The picker (`picker.rkt`), the Library's search dialog, a panel shown as a dialog (`panels.rkt`), Settings
  (`ui/settings-dialog.rkt`) and the recovery dialog (at launch) read no tab in their callbacks. Settings' "Customize
  with Code" button runs a command, which is now a top-level one (§1).
- `ui/panel-view.rkt:45` sends a key to `(current-buffer)` only when its panel is not in a dialog
  (`sends-command-keys?`).
- The native dialogs (Open, Save, a message box) have no Racket callbacks.

A modal dialog keeps the focused tab the same unless a timer or a queued callback moves it, so the focus these
callbacks now read is the command's tab in practice.

**The palette's answers.** `current-answers` is read only in `fill-arguments` (`take-answer!`) and in
`palette-pick`'s test path. That path never opens the dialog when `current-answers` is a list. Both run in a
command's body or its asking, never in a dialog's callback. The real palette's staged asking takes no answers: it
asks the person. So stepping out loses nothing. `command-args-test` (its six real-palette cases) and `palette-test`
pass (§8).

## 3. The mechanism

- `command.rkt` owns a private parameter `command-context`: `#f`, or a box holding a tab (or `#f`). It is opaque to
  `command.rkt`. `editor.rkt` sets a capturer, `(set-command-context-capturer! (lambda () current))`, as ARGS's
  asker and Repeat's recorder are set. The layer rule holds: `editor.rkt` (shell) requires `command.rkt` (pure), not
  the reverse.
- **Captured before the asking.** A `run-command` with no box bound makes one, holding the focused tab **raw**
  (`#f` when nothing is open: capturing must not make the placeholder). The box is bound around all of the command's
  work, the asking and the cancel handler included. A `run-command` with a box bound, whether nested or under
  `call-with-current-buffer`, uses it. So a command the palette asks for, and the palette's pick, get the tab from
  before the palette opened.
- **It dies when that command returns.** `dynamic-wind`'s post thunk empties the box, on return, failure or cancel,
  and an empty box reads the focus. After that, a thread made during the command reads the focus, as today. A
  callback queued during it runs after it, outside it (§0). Either must close over its tab to keep it. Both are
  tested.
- `command.rkt` keeps the boxes now bound in a list (for §4) and exports `set-command-context-capturer!`,
  `current-command-context`, `call-with-command-context`, `call-outside-command` and `command-contexts`. None of
  these go in `rackmac/api`. `editor.rkt`'s `focused-buffer` (today's body of `current-buffer`) and `focus-buffer!`
  are private.
- **A dead box counts as none** (the new lead's point). A thread made in a command inherits the parameter and may
  outlive the command. After the command returns, its box is empty and out of the list of bound boxes. Both
  `run-command` and `current-command-context` treat a box not in that list as no context. So `set-current-buffer!`
  in such a thread cannot refill it and pin the thread to a tab that `kill-buffer!` would never move off, and a
  `run-command` there makes a fresh context. The grep found no thread that calls `set-current-buffer!` or
  `run-command`; a test covers the case anyway.
- **Stepping out costs nothing at idle.** `call-outside-command` binds its four parameters only when one of them is
  set, that is, only while a command runs or a test gives answers. An event while no command runs, which is every
  keystroke, pays four parameter reads.
- `current-buffer` costs one parameter read more: `(let ([c (current-command-context)]) (or (and c (unbox c))
  (focused)))`. `set-current-buffer!` fills the bound box, if there is one, then sets focus, then runs
  `'current-buffer-changed` as it does now. A top-level command costs a box, a `dynamic-wind` and a `parameterize`
  more; this is measured.

## 4. A tab that closes during the command

`kill-buffer!` is the one place a tab closes. It may run outside the command whose tab it closes: the close box
steps out, so it cannot see that command's box through the parameter. So it goes through `command-contexts`. Every
bound box that holds the closed tab is given the tab focus goes to after the close: the neighbour Close Tab picks
today, or the placeholder when none is left. So `current-buffer` never returns a closed tab, and stays pinned
afterwards.

Its own two re-focus calls (`editor.rkt` 241, 251) become one private step, `off-closed-tab!`. It sets `current`,
moves the boxes, and only then runs `'current-buffer-changed`, so no handler reads the closed tab (a test fails if
the hook runs first). Today they call `(set-current-buffer! (current-buffer))`. Inside a command, if focus had
moved to the tab being closed, that call would move focus to the command's tab rather than to the neighbour.

`open-file!`'s binary-file path does `(when (eq? current b) (set! current #f))` for a tab it has just made. That tab
was never in a box, so this path is unchanged.

## 5. View and window

Pinning the tab pins its document, so `current-document` is pinned. `current-view` is that document's **active**
view, which both windows and both panes of a split share. It is not pinned: a click in the other pane or the other
window during the command changes it, as today. `ui-parent`, a dialog's parent, stays the focused window. It is set
by `enter-window!`, not by the command. There is no per-window current tab and no `'current-view-changed`. The
frame's split tables are the current window's, so a command that splits while another window comes forward splits
there. That is unchanged and untested. The test checks only that the document is pinned.

## 6. The wrapper

`(call-with-current-buffer b thunk)` goes in `editor.rkt`, over `call-with-command-context`. It binds a fresh box
holding `b` around `thunk` and empties it afterwards, whether or not a command is running, and leaves focus where it
is. A command run inside it uses `b`. It is for tests, and for running a command against a tab. It does not go in
`rackmac/api` (R3 stays 58).

## 7. The call sites, and work that finishes later

### `set-current-buffer!`: 51 lines in 29 files (`grep -rn`), 46 calls

Five lines are not calls: `editor.rkt`'s `provide`, its definition and two comment lines, and `api.rkt`'s contract.

| Kind | Calls | Where | Change |
|---|---|---|---|
| **C: the command's own switch** (it carries the command) | 26 | `commands.rkt`: 168 (Quit, showing each unsaved tab while it asks), 185 (New Document), 195 (Open), 229 (Quick Open's fallback), 336 (Next and Previous Tab), 434 (Go to Tab 1–9), 490 (Customize with Code), 1102 (the help texts). `editor.rkt`: 233 (Reopen Closed Tab), 299 (Show Activity). `projection-commands.rkt` 27 (Open as Document). `saved-searches.rkt` 201, 242. `office.rkt` 109 (Import Word). `templates.rkt` 206 (New from Template; its menu items are a person's). `show-definition.rkt` 76. `lang-pollen.rkt` 175 (Get Pollen). `annotation-panel.rkt` 230 (Save Review as Note; the panel's button is a person's). `compare.rkt` 105. `tools-menu.rkt` 25 (Scratch Pad). `library/folders.rkt` 180 (Quick Open). `library/search-ui.rkt` 109 (Search Library). `library/start-screen.rkt` 70 (Getting Started). `library/new-note.rkt` 136 (New Note). `md-links-open.rkt` 31 and `library/wiki-ui.rkt` 41 (the `'follow-link` hook, from ⌘-click or a command) | none |
| **P: a person's event** | 12 | `frame.rkt` 199 (close box), 217 (context click), 281 (drop), 321 (tab click). `library/sidebar.rkt` 438. `library/open-recent.rkt` 36 (a menu item). `library/start-screen.rkt` 120. `library/linked-from.rkt` 71, `ext/matters.rkt` 227 and `ext/tags.rkt` 42, 44 (panel actions). `lang-docling.rkt` 164 (a click on a picture in a Docling page; the tab is already the focused one) | none: they come through the dispatcher, so they step out |
| **O: other code the event loop runs** | 2 | `app.rkt` 76 (Finder's Open With), `docling-open.rkt` 106 (a conversion finishing, queued from a thread) | none, the same way. Today both are a bug: if either arrives while a command waits on a dialog, it moves focus, and a body that reads the tab after its dialog acts on the tab that just opened (Go to Line asks in the palette, then moves the caret in `(current-buffer)`) |
| **S: at launch** | 4 | `app.rkt` 96 (files on the command line), `session.rkt` 95, `library/start-screen.rkt` 27, `recovery.rkt` 477 (`recover-on-launch!`) | none |
| **E: `kill-buffer!`'s own re-focus** | 2 | `editor.rkt` 241, 251 | a private focus-only move (§4) |

### Commands that finish later (point 7)

A search of every `thread`, `timer%`, `queue-callback`, `yield` and worker callback in `rackmac/`:

- **None started by a command reads the current tab later.** Each one captures its tab, document or view before it
  defers: Scribble Preview, the Pollen server, Docling's merge-back, the table view, export to Word and to PDF
  (which capture `b` before their save dialog), Compare. **Nothing is fixed.**
- **Docling's Open With** (`docling-open.rkt` 104–121): its thread queues `finish!`, which opens the converted
  file and focuses it. It edits nothing. As kind O above, it no longer moves a waiting command's tab.
- **The key routers** (`text-engine/document.rkt:750`, `docx-view.rkt:644`, `table-view.rkt:432`) queue the command
  bound to a key, and it runs after the key event, at the top level, on the focused tab. That is today's behaviour.
  The tab whose keymap matched the key is captured, but not passed to the command. Only another queued event in
  between could make them differ. Not changed. `call-with-current-buffer` would be the one-line fix, but those files
  are outside Owns.
- **Display only, outside commands:** the toolbar's queued pop-ups (`ui/toolbar-panel.rkt` 124, 221, 254), the
  view's context menu, the Library index and watcher refreshing the sidebar, and the wiki completions' guard
  `(eq? b (current-buffer))` (`library/wiki-ui.rkt:82`; it does nothing when focus has moved, and passes `b` to
  everything after). All read the focus, as they should.

## 8. Tests as built (`tests/command-context-test.rkt`, 19 cases, hidden windows)

The first case runs before any window is made. The rest run with the dispatcher installed.
1. With no window, an event that runs during a command's `yield` is still that command's, as before CONTEXT, and
   no dispatcher is installed.
2. The dispatcher is installed once, with the first window. A second window installs nothing more, and the handler
   that was there before still dispatches.
3. The row's test. A tab click is queued before a command and runs during its `yield`. The edit lands in the
   first tab, and the tab strip, the shown view and the title follow the click.
4. The same, from a timer firing in a modal dialog the command opened.
5. While the command waits, the tab strip, the shown view and the title already show the focused tab (lead's d).
6. A hook the command runs that switches tabs carries the command.
7. New Note's way: a command that makes a tab and switches to it edits the new tab.
8. A nested command (the palette's pick) gets the outer command's tab, also after a click.
9. A thread and a queued callback the command left behind read the focused tab once it returned.
10. A command that fails, or is cancelled while it asks, leaves no context. A thread the command made, run after it
    returned (`call-with-parameterization` with the command's parameterization), cannot refill its dead box. It
    sets tab B and closes it, and `current-buffer` there is not B. A command it runs makes its own context.
11. A command that closes its own tab goes on in the tab focus went to. While it does, a `current-buffer-changed`
    handler never reads the closed tab: `kill-buffer!` moves the boxes before it runs the hook.
12. The close box on the command's tab while it waits on a dialog (lead's e). The command's box moves to the
    neighbour, and the closed tab is not edited.
13. The close box on another tab while a command waits closes that tab, not the command's.
14. A button's command during a wait (lead's 2) gets its own `before-command` and `after-command` and its own
    recording step, and acts on the tab the person chose.
15. `call-with-current-buffer` runs a command against a tab that is not focused, and focus does not move.
16. Cost, as medians of 31 rounds. Three runs at a 1-minute load average of 18–20 (10 cores) measured these
    ranges:
    - `current-buffer` takes 0.027–0.028 µs outside a command and 0.031–0.033 µs inside one.
    - A top-level command's context adds 0.30–0.35 µs.
17. One event through the new dispatcher, while no command runs, adds −0.04 to 0.82 µs (lead's a). That is the
    median of 31 paired rounds of 2,000 events; dispatch timing is noisy at that load. While a command waits, where
    the event steps out, it adds 0.60–1.06 µs; that figure is reported, not held to a limit. The idle figure, the one
    every keystroke pays, is held under 1 µs.

Each mechanism was broken in turn, and each break failed at least one case. The six breaks: no dispatcher, no
chrome step-out, no move off a closed tab, the box not emptied, `call-outside-command` leaving `inside-command?`
alone, and `kill-buffer!`'s old re-focus.

## 9. Not verified here (no test drives the running app)

A real modal dialog during a command, with a real click on the tab strip or the other window; a real second window
coming forward; Finder's Open With during a dialog; whether macOS paints go through the dispatcher.
