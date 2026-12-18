# Commands that ask for what they need (ARGS, written 2026-12-18)

_Piece ARGS of `docs/PLAN-2026-12-18-BEYOND-EMACS.md` (§4 wave 6, §10's brief). Read on `main` at `b4b540d`.
A design note before the code: the lead read it and approved it on 2026-12-18, with conditions (a) to (h), which are
folded in below and marked "(lead, a)" and so on. The owner decided three things: (1) prompts live in the palette's
own field ("Go to Line: "), one argument after another; (2) Escape cancels the whole command; (3) no Repeat command here._

## 1. What a person sees

- **From the palette.** Type "go to", press Return. The list goes away, the field clears, and its label reads
  "Line:". Type 12 and press Return: the palette closes and the caret is on line 12. A command with two arguments
  asks for the second in the same field, the same way. Escape at any point closes the palette, and nothing runs.
- **From a key, a menu or the toolbar.** The palette opens, at its usual place over the top third of the window,
  already asking for the first argument. Everything else is the same. _This confirms the lead's first reading._
- **A choice** (a matter, a Language) lists the choices under the field, and typing filters them, as the palette
  does. With `#:allow-new?`, a last row reads `New: "Smith v. Jones"` once the typed text matches no choice exactly.
  Return on that row answers with the typed text.
- **A wrong answer** (letters for a line number, a number out of range, an empty name) does not close anything. The
  footer says what is wanted ("Type a whole number from 1 to 340"), and the field keeps the text.
- **Help.** The palette's footer and Explain a Command say "Asks for: a line number." The selection is not asked
  for, so it is not listed there.

## 2. The spec forms

```racket
(define-command (go-to-line [n (ask-number "Line" #:min 1 #:describe "a line number")]) ...)
```

Every argument is `[id spec-expr]`, and an argument without a spec is a syntax error. `spec-expr` is evaluated
**once, when the command is registered**, so help and the palette can read it as data. Anything that changes over
time, such as a list of matters, is therefore a thunk the spec calls when it asks. A spec is a value of the struct
`arg-spec`: `kind`, `prompt`, `description`, and the kind's options. `command-arguments` returns a command's specs,
and `command-asks-for` returns the "a line number, a matter" string.

| Form | Value it gives | Options | Default description |
|---|---|---|---|
| `(ask-text prompt)` | a string; empty text is refused unless `#:allow-empty? #t` | `#:initial`, `#:allow-empty?`, `#:describe` | "text" |
| `(ask-number prompt)` | an exact integer, or a real with `#:integer? #f` | `#:min`, `#:max`, `#:integer?` (default `#t`), `#:initial`, `#:describe` | "a whole number" / "a number" |
| `(ask-choice prompt items)` | the chosen item's value; with `#:allow-new? #t`, also any typed text (trimmed, not empty) | `#:allow-new?`, `#:describe` | "a choice" |
| `(ask-file prompt)` | a complete path, **as a string** | `#:describe` | "a file" |
| `(ask-note prompt)` | a Library note's complete path, as a string | `#:describe` | "a note" |
| `(the-selection)` | the main selection's text, a string ("" when nothing is selected) | none | (not listed) |

- **Things that change over time take a thunk** (lead, c): `items`, and `#:initial`, `#:min` and `#:max`, may each
  be a value or a thunk called each time the spec asks (Go to Line's "1 to 340" depends on the document).
- `items` is a list, or a thunk returning one, called each time the spec asks. An item is a string (the label and
  the value), `(list label value)`, or `(list label detail value)` as `pick` takes it. **Values must be strings,
  symbols, numbers or `#t`** (`#f` is refused, because an answer of `#f` means cancel: lead, d). The API's contract
  says so, and `command.rkt` checks it again when it reads the items, since built-in commands do not go through
  the API, because a recording `write`s them and reads them back (§6).
  That is also why `ask-file` and `ask-note` give strings: a Racket path writes as `#<path:…>`, which does not read.
- `ask-file` asks a person with **the system Open panel** that Open already uses (`get-file`), not a folder list in
  the field (lead, g: office users expect the Finder panel, and a typed-path list reads like an IDE). At a file stage
  the palette hides and the panel opens; cancelling the panel cancels the whole command; a later stage brings the
  palette back. Under `current-answers` it opens nothing.
- `ask-note` lists the Library's notes by title (`library-index-notes`), with the folder as the detail. An empty
  Library says so in the empty-state row.
- `the-selection` is **never asked**. It is read when the command runs, from a reader the app sets, and it is
  never stored (§6).

## 3. Where the code lives (the layers)

- **`command.rkt` (pure, as today):**
  - the `arg-spec` struct and the six constructors;
  - `define-command`'s new form and the command struct's new `arguments` field;
  - `current-answers`;
  - the checking of an answer against its spec;
  - the filling logic in `run-command`, and the cancel signal.
- **The two impure pieces are callbacks that `command.rkt` holds, as `set-command-recorder!` is:**
  - `set-argument-asker!` takes `(command specs) -> (or/c (listof value) #f)`, which asks a person for the
    specs in order, `#f` meaning they cancelled;
  - `set-selection-reader!` takes `(-> string?)`.
  - Both are set by `ui/palette.rkt` when it loads. It already requires `editor.rkt` and `picker.rkt`.
  - With neither set, and no answers, asking raises an `exn:fail` that names the command and what it asks for
    ("Go to Line asks for a line number, and nothing here can ask: set current-answers"). It never opens a dialog
    or waits.
- **`picker.rkt`:** `pick` gains stages. It keeps one dialog and changes what is in it (§5).
- **`ui/palette.rkt`:**
  - the asker;
  - the selection reader;
  - the argument stages for each kind;
  - `palette-pick #:ask-arguments? #t`, which returns `(cons name values)`;
  - the footer's "Asks for:" line.

## 4. `run-command`, in order

`(run-command name v …)` and `(run-command/safe name v …)`:

1. It finds the command, as today. An unknown name raises.
2. **It fills the arguments.**
   - The given values fill the asked arguments (every spec but `the-selection`), in order. More values than asked
     arguments raises.
   - Each given value is checked against its spec, and a wrong one raises.
   - `the-selection` arguments are read.
   - The rest are asked: from `current-answers` when it is a list, otherwise from the asker.
3. **On cancel** (Escape, or a `#f` answer), nothing has run yet:
   - no `before-command` hook, no recorder step, no recent entry, no `after-command`;
   - cancel is raised as a value that is **not** an `exn`, so `run-command/safe` and other code's `exn:fail?`
     handlers do not log it as an error;
   - the **outermost** `run-command` catches it and returns quietly. A new parameter, `inside-command?`, marks the
     nested ones.
   - So a command whose body runs another command that is cancelled stops as a whole, which is what "Escape
     cancels the whole command" means.
   - **When the cancel comes after an outer body has started** (a nested command was cancelled), that body may
     already have changed the document, so the outermost `run-command` **still runs `after-command`** for itself,
     and the frame's refresh of the toolbar and status happens (lead, a). It is not recorded and not made recent.
     A cancel before any body has started runs nothing at all.
   - `inside-command?` is bound **around the body only**, not around the asking (lead, b): a command being asked
     for is not yet inside anything.
4. `before-command`, then the recorder is consulted with `(name asked-values)`. Its shape changes from
   `name -> thunk` to `name values -> thunk`. Both ends are mine (`command.rkt`, `record-actions.rkt`).
5. `(apply proc args)`, then the recorder's commit, `note-recent!` (which now also remembers the values) and
   `after-command`, as today.
6. **`#:when` sees no arguments.** It is read before anything is asked, by the palette's ordering and by menus.
   `run-command` does not consult it, as today.

`define-command` with arguments binds a **positional** function of them: `(go-to-line 12)` runs the body and asks
nothing. A direct call runs no hooks and records nothing, as now. WRAP's `(next . args)` composes with it. A
nullary command expands exactly as today.

## 5. One dialog, in stages (`picker.rkt`)

`pick` becomes a thin call of `pick-stages`:

```racket
(pick-stages prompt first-stage next)  ; -> (or/c #f (listof value))
;; next : value-of-a-stage -> (or/c #f stage); a stage is made with make-stage
```

- **A stage** is the field's label, the items (possibly none), columns and cells, a footer, the empty state, and
  `#:typed`: `#f` (only a row can answer, as `pick` today) or `string -> (or/c (list 'ok value) (list 'bad message))`
  for free text, numbers and `#:allow-new?`.
- On Return, `next` is given the stage's value. A stage it returns **replaces the field, the list and the footer
  in the same dialog**. When it returns `#f`, the dialog closes and `pick-stages` returns every stage's value.
- Escape returns `#f` from any stage.
- `pick`'s signature and behaviour do not change (Quick Open, Language, Line Endings and the rest).
- **The field's label.** `text-field-control%` takes its label only at construction, so it gains a small
  `set-label` method (`ui/controls/text-field.rkt`, the lead agreed, in its own commit). Replacing the field at each
  stage would risk losing focus.
- **A stage may be outside the dialog** (the Open panel, lead g): `pick-stages` hides the dialog, runs it, and shows
  the dialog again for the next stage.
- **`pick` answers from `current-answers` too.** When it is a list, `pick` takes the next answer and opens nothing.
  Every existing `pick` prompt then becomes testable without a dialog, as PLATFORM §9.2 M4 asked. The palette's
  own choice of command is answered the same way, which is how the "palette with answers" test runs. An answer
  that matches no item's value raises, as a spec's wrong answer does (lead, e). The test helper
  `call-with-answers` also fails when answers are left over.

## 6. Recording, and the last command

- **The step format.** A nullary command, or one whose arguments are all `the-selection`, is recorded as today:
  `'name`, or `(list 'extend-selection 'name)`. A command with asked values is recorded as
  `(list 'run 'name v …)`, holding only the asked values, in order. With Shift held it is
  `(list 'extend-selection (list 'run 'name v …))` (lead, f): `extend-selection` wraps any step, of which the old
  `(list 'extend-selection 'name)` is the case with no values.
  - Old saved steps still read.
  - `step-command` handles all three forms, and a new `step-values` gives `'()` or the values.
- **Replay** is `(apply run-command name values)` (with `extending-selection?` as today). Given values fill exactly
  the asked arguments (§4), so a replay asks nothing and re-reads the selection. `record-actions.rkt` exports
  `replay-step!` doing this: a function, not a command, since Play is #122's.
- **The last command run.** `(last-command-run)` returns the same shape as a step, or `#f`. It is kept where
  `note-recent!` already runs, with the same exclusion: the palette itself is never "last", so the command chosen
  in it is. Repeat needs nothing more. _This confirms the lead's second reading, in the step's shape._
- **The selection.** A step never stores it, and neither does `last-command-run`: both re-read it when run.
  Re-reading needs no placeholder in the step, because given values never fill `the-selection` arguments.

## 7. `current-answers`

- A parameter: `#f` (ask a person) or a list of answers, used in order by every ask and every `pick` inside it.
- **Answers are values, not typed text:** `12`, not `"12"`. Each one is checked against its spec, and a wrong one
  raises, so a bad test fails at once.
- An answer of `#f` is Escape: it cancels.
- Running out raises `exn:fail` ("no answer left for Line"). It never falls back to a dialog.

## 8. Matters

- Set Matter becomes:

  ```racket
  (define-command (set-matter [name (ask-choice "Matter" matter-names #:allow-new? #t
                                                #:describe "a matter")]) …)
  ```

  It loses `current-matter-prompt`, `ask-matter` and the `racket/gui/base` import.
- **This forces two edits outside the brief's words:**
  - New Note for Matter (`ext/matters.rkt:202`) also goes through `ask-matter`. Dropping the parameter therefore
    means converting it in the same way, in the same file. **I propose doing so**; the alternative keeps the GUI
    import for one command.
  - `tests/matters-test.rkt:35-37` answers through `current-matter-prompt`. It is not in my row. It moves to
    `current-answers`.

## 9. R4: `tests/command-prompt-lint-test.rkt`

_As built, which counts more than the note the lead approved; the lead is told._

- It reads every `.rkt` file under `rackmac/` (`ext/` included) with `read-syntax`, under the module-reading
  parameterization, with no expansion.
- **It counts commands, not calls.** A `(define-command (name …) …)` counts when its body (its keyword options
  left out) calls `pick`, `get-text-from-user`, `get-file` or `get-choices-from-user`, directly or through a
  definition at the top level of the same module, followed transitively. So a helper (`ask-library-name`) and a
  parameter whose default calls the prompt (Find's at `commands.rkt:562`, `ask-comment-text`) count.
  - Counted only directly, as first written, R4 would be **3** (Go to Line, Set Language, Line Endings). Followed
    through the same file it is **17**. The test prints both, with the path to each prompt.
  - A first try that took every `define` anywhere for a helper also counted Move Line Up and Paste, through a
    local `(define s …)` inside Go to Line: only top-level definitions count.
- The allow-list is today's `(file command)` entries, which is ARGS-SWEEP's work list. A new entry fails the
  test, and so does an entry that is gone, so the list only shrinks, and only on purpose (as LINT's does).
- **What it cannot see:**
  - a prompt reached through another module's function or parameter;
  - a local definition that shadows a top-level name;
  - `palette-pick`, `cheat-sheet-pick`, message boxes and the Save panel.

  The test's header says so, so the list is honest about what it counts.

## 10. The API (`api.rkt`), and CONTRACT-LIST's R3 (58)

- **Under `contract-out`, so R3 does not grow:**
  - `ask-text`, `ask-number`, `ask-choice`, `ask-file`, `ask-note`, `the-selection`;
  - `arg-spec?`, `arg-spec-prompt`, `arg-spec-description`, `command-asks-for`;
  - `current-answers`, as `(parameter/c (or/c #f list?))`, and `call-with-answers`, which also fails when answers
    are left over;
  - `run-command`, as `(->* (symbol?) #:rest list? any)`. Today it is `(-> symbol? any)`.
- `define-command` stays the macro it is.

## 11. Files, and what I ask the lead

- **In my row:**
  - `command.rkt`, `record-actions.rkt`, `picker.rkt`, `ui/palette.rkt`, `api.rkt`, `ext/matters.rkt`;
  - `tests/command-args-test.rkt` (new), `tests/command-prompt-lint-test.rkt` (new);
  - this note.
- **Outside it, and agreed by the lead (2026-12-18):**
  1. `commands.rkt`, about 5 lines:
     - the Command Palette's body becomes
       `(define choice (palette-pick … #:ask-arguments? #t)) … (when choice (apply run-command/safe choice))`;
     - Explain a Command's text gains one "Asks for:" line.

     Without the first change, the palette has to close before the arguments are asked, which is a second dialog.
  2. `tests/matters-test.rkt`, the answer helper only (§8).
  3. `set-label` on `ui/controls/text-field.rkt` (§5), its own commit.
- **The new test** runs a two-argument command three ways, with no dialog: the palette with answers, `run-command`
  with values, and a replayed recording. It also covers cancel (no hook, no step, no recent entry), a nested cancel
  stopping the outer command, wrong answers, `the-selection` re-read on replay, "Asks for:", and a nullary command
  unchanged. One case drives the real staged dialog by the palette-test's polling timer: two arguments typed in one
  dialog, then Escape at the second argument.
- **Not in this piece:** no Repeat command, no conversions beyond Matters, no wraps, no prefix or count arguments.
