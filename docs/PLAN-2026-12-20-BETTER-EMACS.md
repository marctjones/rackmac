# Plan: Rackmac as a better-designed Emacs (2026-12-20)

_Written for the owner and the lead from `main` at `1ad1c3e`. The priority in §1 is the owner's. The order in §7 is a
proposal, adopted as the working order unless the owner changes it (decisions §13). Claims about Rackmac's code name a
file and were checked with `grep` on that commit; nothing was run. Claims about Emacs come from the sources in §9._

## 1. The priority (owner, 2026-12-20)

> Prioritize focusing on making the architecture a better implementation of Emacs than Emacs, a more modern designed
> Emacs. That doesn't mean everything has to be implemented like Emacs; the goal is to do it better in a more modern
> language, leaning into the unique advantages Racket offers. [...] Consider what Emacs could do better with a more
> modern design, so that Rackmac extensions and modes are usable by normal office workers. Don't get hung up on
> lawyers: I meant professional office workers.

So the architecture comes first, and the audience is professional office workers in general (`docs/PRODUCT.md` is
updated). Office-worker usability is one of the architecture's requirements, not a separate track: an extension a
developer writes has to come out usable by someone who never reads its code.

## 2. What people keep coming back to Emacs for

These are the properties to keep, though not necessarily in Emacs's form.

- **Everything is a command**, named, documented, bindable, and reachable from keys, menus and `M-x`. A person can ask
  any key or command what it does and jump to its source. Emacs is self-documenting.
- **It is live and malleable.** You can redefine anything while it runs, with no restart and no build. The editor is
  its own development environment.
- **One substrate for everything.** Magit, Org, Dired and mail are "just buffers and commands", so they compose with
  search, completion, macros and keys a person already knows. In the 2022 survey Magit and Org were the most valued
  packages.
- **Small packages compose over shared protocols.** Vertico, Consult, Orderless and Embark each do one thing over
  `completing-read`. That beats one framework that does everything.
- **Hooks and advice** let a person change behaviour they don't own without forking.
- **Longevity and freedom:** decades of stable habits and a free licence. Over a quarter of survey respondents would
  accept real compromises to stay on free software.

## 3. What people hate, and what a rewrite would change

| Complaint | Why it happens in Emacs | What a from-scratch design does |
|---|---|---|
| The UI freezes (long commands, LSP JSON, GC pauses) | One thread with shared global state. Lisp threads are cooperative under a global lock, and the GC stops the world | Concurrency from day one: the UI thread never runs unbounded work, and readers work on snapshots |
| Packages break each other; "config bankruptcy" | One global namespace (prefix conventions), dynamic-scope legacy, advice that changes behaviour invisibly, no isolation | Modules and namespaces, explicit interfaces, visible wrapping, reliable unload |
| One broken package breaks startup | Load errors propagate, and `unload-feature` is unreliable | Each extension fails alone and unloads completely |
| Defaults are baffling and the vocabulary is archaic | Compatibility with 1980s habits | Sensible defaults, modern keys, and plain words |
| Steep onboarding; configuration is code | Customization is mostly Elisp; `customize` is a weak form | Data first (settings, keys, menus, note types as data and dialogs), with code as the escape hatch |
| Rendering looks dated (proportional fonts, images, scrolling) | The display engine is built around a character grid | A modern display engine and a separate toolkit |
| Poor integration with the OS | Emacs is its own environment | Native conventions, clipboard, files and system services on every OS |
| Packages run with full privilege | No sandbox, no permissions | Capabilities and isolation for third-party code |
| The C core is hard to change | 268 C files with little documentation | A core in the same language as extensions, documented, as large as the platform needs (decisions §14) |
| Rich documents are awkward | Everything is a character buffer | A document protocol with text as one kind |

The things people say must survive a rewrite are a real Lisp with a REPL, keyboard-driven work, self-documentation, and
Org- and Magit-class tools. Rewrites that broke too much (Emacs NG, many clones) did not catch on. Lem's lesson is that
an Emacs can drop compatibility and still be an Emacs, if commands, modes, live extension and documentation stay
first-class.

## 4. Racket's advantages, and how far Rackmac uses them

Racket answers most of §3 in the language itself, where Emacs would need runtime surgery. The table is the honest
state today.

| Racket gives | Emacs's weakness it answers | Rackmac today | To do |
|---|---|---|---|
| **Modules and namespaces** | One global namespace | Extensions are modules and reach each other only through `api.rkt` doors (F7). In a checkout, `eval.rkt` rejects other requires; in `Rackmac.app` the check passes everything through | Enforce the boundary in the bundle too; a checked list of each door's names (hardening 9) |
| **Contracts with blame** | Errors surface far from their cause | `contract-out` in 10 files under `rackmac/`. Many `rackmac/api` exports are bare (R3) | Every door and every `rackmac/api` export under a contract, with blame naming the extension in the Activity log |
| **Custodians** | No reliable unload; leaked timers and processes | Each extension gets a custodian while it loads (`owner.rkt`). Work it starts after load (a callback that starts a thread or a timer) is not under it | Hardening 10: every callback runs under its extension's custodian and parameterization. Unload means undo plus custodian shutdown, proved by a GC leak test (hardening 8) |
| **Preemptive green threads, events (`sync`), places** | Single thread; long work freezes typing | Text is immutable and readers work on snapshots. Slow filters, listeners and hooks are named but never stopped (`extension-budget.rkt`). No places | A concurrency rule (§5.3): the UI thread runs only bounded work, long work runs on threads over snapshots, CPU-heavy work (parsers, index, spelling) in places. A command can be cancelled with `break-thread` (a reliable Stop, where Emacs's `C-g` is a hope) |
| **Parameters** | Dynamic scope as a global free-for-all | 63 files under `rackmac/` use parameters; settings have scopes and contracts | Make settings the one scoping story: global, Language, folder, document. "Where did this value come from?" answers with the layer and the extension |
| **Continuations and prompts** | Commands that ask block the loop | ARGS: commands declare what they ask for (`docs/COMMAND-ARGS-DESIGN.md`). R4 counts prompts still inside bodies | R4 to 0. The same declaration drives the palette, a form, a toolbar button and a script |
| **`#lang` and macros** | Configuration is general code or nothing | `#lang rackmac` exists | Small declarative languages for what office workers make (note types, forms, toolbars, keymaps as data). The other thread's plan covers their content |
| **Security guards and sandboxes** | Packages run with full privilege | One file uses a security guard. Extensions run with full privilege (`owner.rkt`: "hygiene, not a sandbox") | Capabilities for third-party extensions: a manifest declares files, network and processes, and `current-security-guard` enforces it. Built-ins stay trusted |
| **Impersonators (wrapping with a contract)** | Advice is invisible and order-dependent | `wrap-command!` (WRAP) is listed in help and gone on unload | Extend it: every wrap, hook and setting override shows on "What does this do?", in order, with its extension |
| **Typed Racket, Scribble, raco pkg** | An untyped core; docs separate from code; MELPA | Not used | Optional types on the text model; help generated from command metadata; packages with versions (the other thread) |

## 5. The design, stated as principles

Each principle has a test or ratchet that proves it, because a principle with no check drifts (fast path, 2026-12-19).

1. **A small core; everything else is an extension.** Done at Closing (127 modules). The core still names features in
   31 places (F10). **Check:** F10 at 0.
2. **Every extension is isolated and fully reversible.** It has its own module and namespace, reaches others only
   through doors, runs under its own custodian, and unloads leaving nothing behind. **Check:** F6, plus the GC leak
   test, plus the bundle boundary test.
3. **Typing never waits.** Callbacks on the UI thread have a budget. Past the budget an extension is named, and with a
   setting it is disabled for the session. Long work runs off the UI thread over snapshots. Any command can be stopped.
   **Check:** R5 (every callback timed), a keystroke-latency ratchet, and a test that a hung command can be stopped.
4. **Nothing changes behaviour invisibly.** Every wrap, hook, key and setting knows which extension made it. "What does
   this key do?" and "Where does this setting come from?" show the whole chain. **Check:** a test that a wrap, a hook
   and a setting override by a test extension all appear in the explanation.
5. **Text is a value, and a document is more than text.** The engine's immutable text and transactions stay. Non-text
   documents (Word, tables, Docling) use the same protocol, so commands, search and undo compose across kinds.
   **Check:** the document-kind registry (hardening 1), with no kind named in the core.
6. **A command declares itself once and appears everywhere.** Its title, help, arguments, applicability and icon
   generate the palette entry, the menu item, the toolbar button, a form and a scriptable call. This is how a
   developer's extension comes out usable by an office worker without extra UI code. **Check:** R4 at 0, and a test
   extension whose one declaration shows up in all five places.
7. **Data first, code second.** What office workers customize (settings, keys, toolbars, note types, templates) is
   data, edited in dialogs and stored in readable files, with "Show as Racket" as the bridge. **Check:** each such
   registry loads from a data file in a test.
8. **Safe by default.** Third-party extensions declare capabilities and are held to them. **Check:** a test extension
   that reaches a file outside its declaration is refused, and the refusal names it.
9. **Modern defaults and plain words.** This is already a rule (`tests/vocab-test.rkt`).
10. **Verified on all three systems** (decisions §12).

## 6. Where Rackmac stands against Emacs today

It is ahead on the text model (immutable text, transactions, an undo tree, snapshots), on unloading, on contracts at
part of the boundary, on per-extension failure reporting, on declared command arguments, on visible wrapping and on
non-text documents. It is behind on principle 1 (31 names in the core), principle 2 (work after load, the bundle
boundary), principle 3 (slow work is named, never stopped or moved off the thread), principle 4 (only wraps are
explained), principle 8 (no capabilities) and principle 10. Emacs also keeps decades of ecosystem and documentation
that no design can replace. The claim "better than Emacs" is fair once principles 1 to 4 have their checks green.

## 7. The order of work (proposal, the working order unless the owner changes it)

The owner has approved one part of this order: hardening items 2, 8, 9 and 10 come before items 3 to 7 (developer-tools plan,
decision 2, 2026-12-20). A1 and A2 put them there.

The architecture comes first. Each stage ends with its checks green on all CI systems.

| Stage | Work | Hardening items | Proves |
|---|---|---|---|
| A0 | Linux CI gates and a Windows job (decisions §12, 12a). Cheap, and needed before any claim | 12a | 10 |
| A1 | The core names no feature: the document-kind registry, the open hook table, keys and smoke checks moved to their owners | 1, 2, 11 | 1, 5 |
| A2 | Extensions fully isolated: callbacks under the extension's custodian, the GC leak test, door name lists, contracts on every door and `rackmac/api` export (R3 to 0), the bundle boundary | 10, 8, 9 | 2 |
| A3 | Typing never waits: every callback timed (R5), disable-for-session past the budget, a Stop that breaks a command's thread, the index, parsers and spelling in places, then "load on first use" for the 50 ms start-up budget | new, plus the start-up budget | 3 |
| A4 | Nothing invisible: one "What does this do?" for keys, commands and settings, showing wraps, hooks and overrides with their extensions | new | 4 |
| A5 | The rest of the core cleanup: the four single slots, Docling's split-view cases, the Word page setting, `eval.rkt`'s library list, the `commands.rkt` split | 3, 4, 5, 6, 7 | 1 |
| A6 | **Done (2026-12-21):** the loader refuses internal modules to a third-party extension (rackmac/doors.rkt), and runs it under the files, network and programs its `capabilities` submodule declares plus the person's grants (Grant Extension Permission…); EXT-LOADER-DESIGN §9 | new | 8 |
| A7 | Commands declared once and shown everywhere: R4 to 0, the five-place test | (ARGS-SWEEP) | 6 |

**Where it stands (2026-12-21, branch `claude/project-thread-nogf02`).** A0, A1, A2 and A7 are done: CI on three
systems (Windows reports, not yet gating), the core names no feature, extensions are isolated with contracts on every
door, and R4 is 0 (every command declares its arguments). A3 has its first half: slow extensions are reported and then
turned off, and Stop undoes a stuck command. A5's items 1, 2 and 11 are done; 3, 4 and 7 are next after A3's worker.

**The order from here (owner, 2026-12-21: "finish the core, including performance optimization"):**
1. The performance pass: absolute benchmarks (`tools/bench.rkt`, reported on every CI run), then optimization against
   them. First results: start-up loads less (2.9 to 2.6 s here); a keystroke in a 5 MB formatted note is O(note size)
   (#698), the largest gap.
2. A3's shared worker (#616), measured before more places are added.
3. A4, "What does this do?" (#619, #653).
4. #618, Word, Docling and Publishing load on first use, after A7 (owner, 2026-12-21).
5. A6, capabilities, on the three tiers.

Before the extension API is offered to outside developers (owner, 2026-12-21): a Scribble reference for the stable
doors (#699), property tests with rackcheck (#700), and tabs as functions over a contracted value (#701).

**Beside it, at lower priority:** 12b (the macOS-only rework list, decisions §12) as one lane, and the other thread's
plan (developer tools and no-code modes for office workers), which builds on A2 and A4. Item 13's small items go wherever
a slot is free.

## 8. Decisions for the owner

Decided on 2026-12-20 and 2026-12-21, recorded in the decisions doc: no limit on the core's size (§14); every file
format implemented natively in Racket, with other tools as test references only, and FFI decided case by case
(approved for PDF rendering); Rally, the widget framework, is its own repository included as a submodule (§14, §15);
third-party extensions require only the stable doors (§15); load on first use after A7.

1. **Capabilities (A6): decided (owner, 2026-12-20): yes, with a grant in Settings.** Third-party extensions declare
   the files, network and programs they use and are held to it. Built-ins stay trusted, and a person can grant more in
   Settings.
2. **Disable a slow extension for the session (A3):** automatic, or only offered? (Taken as recommended unless the
   owner says otherwise.) Recommended: offered in the
   information bar, automatic only after it has blocked typing three times.
3. **Places for the index, parsers and spelling (A3):** this costs memory and start-up time per place. (Taken as
   recommended unless the owner says otherwise.) Recommended:
   one shared worker place, measured before adding more.

## 9. Sources

- Ask HN, "If you were rewriting Emacs from scratch, what would you do differently?" (2024):
  https://news.ycombinator.com/item?id=41821545
- Results of the 2022 Emacs Survey (EmacsConf 2022): https://emacsconf.org/2022/talks/survey
- "Why not to use Emacs", neonvagabond.xyz: https://neonvagabond.xyz/articles/why-not-to-use-emacs.html
- E. J. Karlsson, "The GNU Emacs Architecture", Uppsala University thesis (2026):
  https://gwern.net/doc/cs/lisp/emacs/2026-karlsson.pdf
- "The Emacsen family, the design of an Emacs and the importance of Lisp" (EmacsConf 2023):
  https://emacsconf.org/2023/talks/emacsen/
- Lem's draft vision, goals and non-goals: https://github.com/lem-project/lem/wiki/lem's-draft-vision,-goals,-non%E2%80%90goals
- Emacs Lisp coding conventions (the prefix rule in place of namespaces):
  https://www.gnu.org/software/emacs/manual/html_node/elisp/Coding-Conventions.html
