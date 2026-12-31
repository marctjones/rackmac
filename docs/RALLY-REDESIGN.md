# Rackmac and Rally's redesign

_Study of 2026-12-31. Rally's redesign was read at `ff9de301` (its `docs/DESIGN.md` section 14, decisions D1 to D20, and `ROADMAP.md`); none of it is built. Rackmac was read at `ddb83e2c`, on Rally 0.74 (`6db84d1a`). Nothing in Rackmac was changed. Numbers like rally #830 are issues in Rally's repository._

## 1. In short

- **Yes, it affects Rackmac, a lot, over many releases.** Marc decided (D17) that Rackmac adopts Rally's commands, work (its undo) and kinds, once Rally's are finished. What Rackmac needs and they lack goes to Rally as requirements: sections 2 to 5.
- **The first release already breaks something.** It makes reading a signal off the window's thread an error (rally #780). Rackmac does that at every edit. Rackmac has to change first: section 7.
- **Stop, the deadlines and the memory limits do not depend on Rally's**, so D9 takes nothing from them: section 6.
- **Rally #872 would take them away**, because it deletes Rackmac's own compartments, strikes and invoker. Marc decided on 2026-12-31 to keep those ([DECISIONS.md](DECISIONS.md), entry 49).
- Until Rally's command, history and kinds are out, Rackmac builds no new machinery of its own for them. Formats, features and corrections go on: section 9.

"Covered" below means that Rally's plan says so, not that it was tried.

## 2. Commands (D4, rally #830 to #838)

Rally's plan covers typed parameters, optional ones, the effect (`'read`, `'ask`, `'change`), the reason why a command is off, one table that menus, keys, palette, scripts and tests read, a changed command showing at once, code that runs as its owner, and a signature that is plain data for an extension in another process.

| Rackmac needs | Missing in the plan | Where Rackmac relies on it |
|---|---|---|
| A command that runs long, off the window's thread, and can be stopped | Such a run, and its end told later | `rackmac-kernel/private/loop.rkt` |
| A run that fails or is stopped leaves nothing behind | Its steps removed as if never made, with what could be redone before it | `loop.rkt`, `private/document-services.rkt`, `rackmac-parts/history` |
| Commands for a region, mode, document, kind, folder or everywhere. The narrowest wins; when an owner ends, the entry before returns | The table has only adding. It needs tables behind one another and one rule for which wins | `private/scope.rkt`, `private/resolve.rkt`, `registry.rkt` |
| Going round another owner's command, visibly, and taking that off again | Wrapping. Changing a command replaces it | `private/register.rkt`, `part/short.rkt` |
| Whether a command applies *here*, and a format that turns others' commands off with its reason | A test that gets the place, and reasons added by another owner | `private/command.rkt` (`command-limit`), `rackmac-parts/wordprocessor/limits.rkt` |
| An argument's default from the place, any argument from what is selected, and several values for one | All three. `#:more` is an action beside the choices, not more values | `private/command.rkt`; PDF, slides, pictures, versions |
| Asking through a part that can be replaced | Rally asks with its own window | `rackmac-shell/asker.rkt`, `rackmac-parts/picker` |
| A key or menu entry that holds a command with values given | An entry that is more than a command's id | `private/command.rkt` (`invocation-template`), `part/short.rkt` |
| Leave for each command: who may run, replace or go round which; and who calls, which the caller cannot claim | Three effects are coarser than this | `private/grant.rkt`, `private/permission.rkt`, `private/context.rkt` |
| Recording typing, moves of the caret, "what is selected when played" and things by their address; Repeat | Rally records calls of commands, and says that moves of the caret are not recorded | `rackmac-shell/recording.rkt`, `private/step.rkt`, `private/run-log.rkt` |
| A run that starts further runs (Quit asks for each document) | Follow-up runs | `private/context.rkt`, `loop.rkt` |
| An operation of the door that waits on its client's own thread, and an extension's command that tells its result, its failure or that it was stopped | `door-operation` goes in rally #834, and no replacement for `#:thread 'session` is named | `rackmac-shell/apart/stand-in.rkt`, `rackmac-shell/claude-code.rkt` |

## 3. Undo and history (D5, rally #839 to #843)

Covered: public kinds of change, authors, groups, times and labels, taking back one step, long texts as changes and not as whole values, saved steps, and a list of steps.

| Rackmac needs | Missing in the plan | Where Rackmac relies on it |
|---|---|---|
| Undo and redo for one source (one request to the assistant) beside the person's own, and to know first which later steps depend on it | rally #841 takes `undo-queue`, `history-undo-at` and `history-undo-plan` out of the public modules. A work has one rule for what Undo takes. Keep these names, or give a work several named queues | `rackmac-kernel/part/undo.rkt`, `rackmac-parts/history/steps.rkt` |
| A change made for an earlier version, moved past what came since | A version number, "changes since", and applying to an earlier version | `rackmac-parts/documents/table.rkt` |
| A change that is no step, such as one from the disk | Moving the steps past it without adding one | `history/steps.rkt` (`history-map`) |
| Listeners that get the change itself, and a filter that can refuse it first | Both | `documents/table.rkt` |
| Dropping a run's steps as if never made | See section 2 | `history/main.rkt` |
| Kinds of change that belong to a part, run as that part, and stay readable when it is loaded again | What becomes of steps whose owner has ended | `rackmac-kernel/private/part-kind.rkt` |
| Use from a thread that is not the window's | `work-commands` takes a signal | `loop.rkt` |

## 4. Kinds (D16, rally #844 to #848)

Covered: a name, a test, a label, a key, finding a thing by its key, an owner, and kinds made from records.

Missing: a kind under another kind, with its commands; reading one from typed text; the choices for one, worked out from the place and only when needed; the command that a click runs; the word for it in a question; examples; and the text, parts and cells of whatever is shown, so that Find, Copy and Select All work on it. A kind whose answer is a file or folder must also give the leave to use it. An owner must be able to add and remove kinds while the program runs.

Rackmac relies on these in `rackmac-kernel/private/presentation-type.rkt`, `private/presentable.rkt`, the picker and the recordings. There are about 45 types.

## 5. Documents (rally #870)

The shell's files already run on Rally's `document-set`, recovery and settings (`rackmac-shell/files.rkt`). What the plan does not say:

- kinds of document with a parent, and several kinds in one set;
- the original bytes kept beside the value, so that an unchanged file is saved byte for byte;
- kinds that are only read, and whether a kind keeps everything or loses something;
- readers loaded only when first needed;
- a part that owns a kind, and goes and comes while documents of it are open.

## 6. Stop, deadlines and memory limits (D9, rally #812)

**Nothing in Rackmac depends on Rally's breaks or limits.** Rackmac sets no limit on Rally's owners and never calls `end-call!`, `unbroken` or `interruptible`. It has its own:

- Off the window's thread, a part's call runs in a thread of its own under a custodian, with a deadline and a memory limit (`rackmac-kernel/private/compartment.rkt`).
- On the window's thread, a watcher of Rackmac's breaks a part's own code when it takes too long, and holds breaks back while the part is inside Rally. Three strikes turn a part off.
- Stop breaks the thread that runs commands, and ends it if that does not help (`private/loop.rkt`). The key is a hook at the root of the window (`rackmac-shell/stop.rkt`).

**Tried:** a scratch copy with Rally's `unbroken`, `interruptible` and holding of breaks made to do nothing, and `end-call!` made to write to a file. 36 test files then pass, among them those of time limits, attacks, stuck views, Stop, live change and strangers' parts. One test of the assistant's panel waited in vain once, with other tests running beside it, and passed when run alone. `end-call!` was never called. This was on Linux without a window; real windows, macOS and Windows were not tried.

What Rackmac needs Rally to keep:

- A break that a program sends during a callback raises `exn:break` there, is reported, and the window goes on. Rally #812 promises this.
- Keys that a hook at the root sees first; owners with custodians; `invoke-callback`, `call-as-owner`, `element-owner`.
- The post queue (rally #809) still wakes the window when the posting thread is ended between adding and waking.

**Rally #872 is another matter.** It goes further than D17, which names commands, work and kinds, and deletes Rackmac's invoker, strikes and compartments. Marc chose (DECISIONS.md, entry 48) that only strangers' parts run in a program of their own, while his own and the shipped ones stay inside. An endless loop in one of those would then freeze the window, and the Stop key with it. So Rackmac keeps them, on top of Rally's owners: Marc decided that on 2026-12-31 (entry 49). Rally #872 already allows this if the issue lists what stays and why.

## 7. The first thing that breaks: signals off the window's thread (D2, rally #780)

Rackmac's commands run on the kernel's thread, not the window's. `signal-ref`, `signal-peek` and `signal-observe!` will raise there. A log of such reads in the same trial names these places. A few may be the tests' own calls and not the program's.

| Where (`rackmac-shell/`, unless said) | What is read |
|---|---|
| `commands.rkt`: `read-only-document?`, `document-to-change?`, `why-to-read` | Whether a document may be changed: at every edit, in whether commands of notes and slides apply, and for the assistant and formulas |
| `completing.rkt`, `note-names.rkt`, `what-does-this.rkt` | The document in front, and its path |
| `folders.rkt`, `note-calendar.rkt` | The folders of notes and their files |
| `code-apart.rkt`, `note-timing.rkt` | Whether something is running, for the command that ends it |
| `status.rkt`, `keys.rkt` | The message shown, and the keys waited for |
| `apart/stand-in.rkt` | Whether a stranger's part has ended. Rally's `start-extension` also reads a signal there, because Rackmac calls it from the kernel's thread |

The list is what 36 test files reached, so there can be more. The correction is one rule for Rackmac's shared state: a box that any thread may read, and a signal beside it for the window. Rally should offer a way to read an extension's state from another thread, or an event for its end. This is #1088.

## 8. Names taken from `rally/private` (rally #867, which waits for nothing)

In the product:

| Name | Module | For |
|---|---|---|
| `decoration-source-key` | `tree/text-decoration.rkt` | `rackmac-elements/handed.rkt`: knowing Rally's own decorations. It also reads a `text-search`'s pattern with `struct->vector` (rally #535 asks for readers) |
| `property-spec` and nine of its readers | `tree/property.rkt` | `rackmac-elements/own-element.rkt`: controls that parts define. Rally's slots (rally #797) change this |
| `startable-again!` | `base/own-program.rkt` | `rackmac-shell/apart/stand-in.rkt`: strangers' parts in the packaged application (#1087, rally #768) |
| `native-set` | `platform/private/native-set.rkt` | `tools/package/main.rkt`: which native libraries go in |

In tests and measurements only:

| Names | For |
|---|---|
| `native-window-frame-times`, `signals-posted-evt` | How long frames take, and waiting for signals |
| `native-window-frame`, `drawing-backend-read-frame`, `frame-backend`, `window-png` | Reading pixels |
| `native-window-handle`, `window-ns-view`, `window-ns-window`, `win32-window-hwnd`, `win32-window-scale-of`, and Cocoa's points and strings | Real keys and clicks in window tests |
| `native-window-backend`, `test-backend-control` | A change of the system's text size |
| The readers of `mechanisms/menu-bar.rkt`: items, labels, action, checked, enabled, why off, shortcut | Reading the menu bar |
| `root-drag-over!`, `root-drag-leave!`, `arriving-drag-data` | Dragging something in |
| `current-unshifted-key`, `current-passes` | Shortcuts; the connection to Claude Code |

Two more reach past the public modules without being in `rally/private`: `rally-tests/temp.rkt` in five tests, and `rally-text`'s modules directly. The list of rally #867 has names that Rackmac no longer takes (the clipboard's, `register-font-file!`, `drawing-backend-families`, `current-drawing-backend`, `files-macos.rkt`) and lacks several of these. Rally #868 says that no file of Rackmac requires `rally/documents`, `rally/door` or `rally/forms`; they do: 16, 2 and 1, without tests. The move to Rally 0.81 may change this section.

## 9. Order

1. **Now:** #867's names, as Rally makes them public, and section 7 before the first release of the redesign (its milestone A1).
2. **A1 to A6 and the text releases:** take each as it comes. They are mostly renames and speed. Parts see Rackmac's own libraries (`rackmac/...`), so a person's own part should not notice.
3. **After one command (A7):** do the comparison of rally #868 against what was built, starting from sections 2 to 5.
4. **Then, one at a time:** kinds (after A9), since commands name them; commands; undo (after A8); documents last.
5. **Rally #872:** only errors under the owner's name. The rest stays.

**Not to build until then:** new machinery of Rackmac's own for commands, for the tables of menus, keys and Find a Command, for scripts and recording, for undo's queues and saved steps, for presentation types and forms, for recovery and sets of documents; its own tables and lists; and more on `door-tool` and `door-operation`.

**Goes on:** file formats, kinds of document, features in parts, corrections, speed.

**Stays Rackmac's:** compartments, grants and permission, Stop, the loop, and the registry for what is not a command.
