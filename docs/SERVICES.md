# Replaceable services

_Status: signed by the owner on 2026-12-21 (#875). Its one open question was decided the same day (#875, milestone Core 0). This is the specification of layer 1 of
[ARCHITECTURE.md](ARCHITECTURE.md) §2.6, the parts of the editor that ship with Rackmac and that a person can
replace while it runs. Since 2026-12-24 a provider is a part ([REDESIGN.md](REDESIGN.md) §3.2, §3.12), and there is no package `rackmac-services`: the shell declares the
services that need a window, in the module that has the service's name (`rackmac-shell/picker.rkt`), and the kernel declares documents, history, settings and the clock. Explain and recording are not built.
Binding names are this document's; where a kernel binding is named, `KERNEL.md` is the authority and wins if the two disagree. Presentation types and `gen:presentable` are specified in
`PRESENTATIONS.md`; layers, consent and capabilities in `TRUST.md`._

## 1. What a service is

Emacs's `completing-read` is a protocol with many front ends (Vertico, Ivy, Helm), and a person who prefers another
one installs it without patching anything. That is the property this document generalises. A **service** is a part
of the editor that

1. is used by many callers (the shell, commands, extensions),
2. has one implementation at a time, chosen by the person, and
3. can be replaced without changing any caller.

Every service is exactly three things:

| Part | What it is | Where it lives |
|------|------------|----------------|
| **Contract** | The protocol: its operations, the values they take and return, its state type, its invariants, a version | `rackmac-services/<service>/contract.rkt`, a module with no implementation |
| **Slot** | An entry of the kernel's kind `service-slot`, keyed by the service's name: its contract, default provider and deadlines. `service-ref` resolves it by scope to the provider in use | the kernel registry (§3; KERNEL.md §7.6) |
| **Default** | The provider Rackmac ships; always installed, never unloadable, the fallback when anything goes wrong | `rackmac-services/<service>/default.rkt` |

A **provider** is an implementation of one service's contract: an immutable struct of procedures, made by the
constructor that the contract module exports, with an owner (the extension that registered it), a definition site
and a description. A provider is registered as an entry of the kernel's kind `service` under its service's key, so an
installed provider is visible, owned, wrappable like any entry, and removed when its extension unloads. Several
providers may be registered under one key; §3 says which one `service-ref` answers.

What is *not* a service: anything that must hold for the editor to be safe or to keep working. The kernel keeps
those (§6), and no provider can turn them off.

### 1.1 Services and entries

Most customisation does not replace a service. It adds **entries** that the service reads: a matcher, a key binding,
a menu item, a status segment, a panel, a setting. The split matters for trust (§5):

- An *entry* contributes data or a small function to whatever service is installed. Swapping the picker keeps every
  matcher, because matchers are not part of the picker.
- A *provider* replaces the code that sees everything the service sees: every key typed, every candidate offered,
  every document written to recovery.

The catalogue (§7) names, for each service, the entry kinds it reads. A replacement provider must read them too
(it is part of each contract), so contributions never depend on which provider is in the slot.

## 2. Declaring a service

A service is declared once, in its contract module, with `define-service`. It is a macro because it defines a set
of bindings and checks them at compile time; its runtime is plain functions.

```racket
;; rackmac-services/picker/contract.rkt (illustrative)
#lang racket/base
(require rackmac/kernel/service racket/contract/base)

(define-service picker
  #:version (1 0)
  #:title "Picker"
  #:scopes (global mode document-kind)        ; where the slot may be set (§3.2)
  #:state picker-state?                       ; the state the service owns (§4.3)
  #:operations
  ([open   (-> pick-request? context? picker-state?)]
   [step   (-> picker-state? pick-event? context? (values picker-state? pick-outcome?))]
   [view   (-> (obs/c picker-state?) view-description?)])
  #:hot (step))                               ; on the typing path: first-order contracts only (§8)
```

It defines and exports, each under `contract-out`:

| Binding | What it is |
|---------|------------|
| `picker-provider` | the constructor: keyword arguments, one per operation, plus `#:name`, `#:title`, `#:description` |
| `picker-provider?` | the predicate |
| `picker/c` | the contract a provider must satisfy (operation arities and contracts, version) |
| `picker-open`, `picker-step`, `picker-view` | the **front functions**: what callers call |
| `picker-service` | the service descriptor value (name, version, scopes, state contract), for Explain and tests |

Callers only ever call front functions. A front function, on each call:

1. resolves the slot for the call's context with the kernel's `service-ref` (one immutable-hash lookup and the
   scope resolver),
2. invokes the provider's operation through the kernel's one invoker: as the provider's owner, under its deadline,
   with the operation's contract applied so that blame falls on the provider, and
3. on an error, a contract violation or a missed deadline, records a strike (§4.5) and answers from the default
   for this call.

So late binding, ownership, blame and fallback are properties of the front function, not something each caller or
provider remembers to do. This is the services' share of complete mediation (the evaluation's "one invoker").

A provider is written against the contract like any other value:

```racket
;; my-picker.rkt, in the person's own extensions folder (layer 2 after approval)
#lang racket/base
(require rackmac/api rackmac/services/picker)

(define (open req ctx) ...)
(define (step st ev ctx) ...)
(define (view st/obs) ...)

(register-provider!
 (picker-provider #:name 'vertical-picker
                  #:title "Vertical picker"
                  #:description "One column, candidates under the prompt, no window."
                  #:open open #:step step #:view view))
```

## 3. The slot

### 3.1 The slot is chosen by a setting

The kernel's kind `service` holds, under each service's name, every registered provider of that service, one entry per
provider name, each checked at `register!` against the contract in the service's `service-slot` entry. `service-ref`
takes the service's name and the context's scope chain and answers the provider named by a **setting**,
`services.picker`, `services.keys` and so on, as resolved in that chain, or else the slot's default. The provider is
chosen when a command's context is made, which is why swaps land between commands (§4.2).
That one choice gives the slot everything settings already have, with no mechanism of its own:

- it is chosen on the Settings page (§7.8) or in `settings.rkt`, the text-first settings file;
- it is resolved by scope, so it can differ per mode or document kind where the service allows it (§3.2);
- changing it is a transaction, so it is undoable, recorded, and shown in Explain with who set it;
- safe mode (#134) is "every `services.*` setting at its default".

Registering a provider **offers** it: it appears in the setting's choices. It does not take the slot. The slot
changes only when the setting changes: the person picks the provider, or their own code (`init.rkt`, layer 2) sets
the setting, which Explain records as "set by init.rkt". An extension that registers a provider and sets the slot
for itself in the same load is refused, so installing an extension never silently replaces a service.

A setting that names a provider that is not registered (its extension was unloaded, or failed to load) resolves to
the default, and the editor says so once in the message area.

### 3.2 Scope

Each service declares the scopes at which its slot may be set. A service whose state spans the whole workspace has
only `global`; a service a person might want different per kind of document allows more.

| Service | Scopes | Why |
|---------|--------|-----|
| Asker | global | arguments are asked the same way everywhere |
| Reporter | global | one Activity list |
| Picker | global, mode, document kind | a different picker for code is reasonable |
| Keys | global, mode, document kind | modal editing in code documents only is a common wish |
| Menus | global | one menu bar per window |
| Toolbar, Status | global, mode, document kind | bars already follow the document (PRODUCT.md, "The toolbar") |
| Panels | global | panels are placed in the one dock layout |
| Settings pages | global | |
| Save and recovery | global | one recovery store, one session |
| Explain | global | |
| Recording | global | one log |

The scopes are the kernel's (document, region, mode, document kind, folder, global); a service may not invent one.
Region and folder scopes are allowed for no service in version 1.

## 4. Installing, swapping and removing a provider

### 4.1 Install

A provider reaches the registry the way any entry does: an extension calls `register-provider!` while it loads.
`register-provider!` checks, before anything is recorded:

1. the provider satisfies the service's `…/c` contract (operation arities, the declared operations all present);
2. its contract **major version** equals the service's (a provider for picker 1.x installs on picker 1.3, not on 2.0);
3. the registering extension's layer may provide services (§5).

A failure refuses the registration with a message that names the extension, the service and the reason, and Explain
lists the refusal under the service.

A provider may also be given in a manifest (`TRUST.md`): `(provides (service picker vertical-picker))`. The loader
then knows before running the extension's code that it offers a provider, and the consent prompt says so.

### 4.2 Swap

A swap happens when the slot's setting resolves to a different provider than before: the person picked another one,
undid a change, entered or left a scope with its own value, or the provider in use was unloaded. The kernel runs it
as one step, between commands, never inside one:

1. **Hand over the state.** The service's state is a value whose contract belongs to the service, not to the provider
   (§4.3). The old provider's state is passed to the new provider's `adopt` operation, which every contract has
   (default: keep the state as it is). Whatever the new provider returns is the state from now on.
2. **Re-render.** The slot is a signal; every view the service drew (`view` operations) is rebuilt from the new
   provider against the same state signal. An open picker stays open, with the same query and highlighted row, now
   drawn by the new provider.
3. **Commit.** The swap is complete. If `adopt` or the first `view` fails, the swap is rolled back: the setting keeps
   its new value (the person's choice is not lost), the slot resolves to the previous provider for this session, and
   the message area and Explain say why.

A swap never interrupts a running command. If one is running, the swap waits for it to end; Stop ends it at once.

### 4.3 State belongs to the service

Each contract defines its state as a value type: the picker's query, candidates, highlighted row and stage; the keys
service's pending key sequence and mode; recovery's schedule. Because any provider must accept the service's state,
a swap carries it over with no migration code in the common case, and a provider cannot strand the person in a
state only it understands.

A provider that needs private data keeps it in the state's `extra` field, an immutable hash keyed by the provider's
name. On a swap the new provider sees the old one's `extra` and may ignore it; it is dropped when the provider is
removed. Providers keep no other state: no module-level `set!`, no mutable struct (the kernel rule of
ARCHITECTURE.md §7 applies to layer 1).

### 4.4 Remove

Unloading the extension that owns a provider removes the provider entry. If a slot named it, the slot resolves to
the default and the swap of §4.2 runs with the default as the new provider. The setting is left as the person wrote
it, so reloading the extension brings the provider back into the slot.

The default provider of each service is owned by Rackmac and cannot be unloaded.

### 4.5 Strikes and fallback

The front function records a **strike** against a provider when one of its operations raises, breaks its contract,
or misses its deadline. A provider with three strikes inside one minute (a setting, `services.strike-limit`) is put
out of the slot for the rest of the session: the slot resolves to the default, the message area says which provider
was set aside and why, and Explain shows the strikes with their errors and blame. The provider stays registered; the
person can put it back from Explain or the Settings page.

This is MINIX 3's reincarnation server in the small: a supervisor in the kernel that restores a working service, and
here the working service is always available because it is the shipped default.

### 4.6 Customize a Copy

"Customize a Copy" (#840) applies to services: it copies the default provider's source into the person's extensions
folder under a new provider name, approves it (decision 5 in `DECISIONS.md`: one approval pinned to the content),
loads it and sets the slot to it. The person then edits a working provider rather than starting from nothing. Racket
cannot patch a function inside a compiled module; it can put a different module behind a slot.

## 5. Who may provide a service

_Decided by the owner, 2026-12-23: code that was given access to that service (`DECISIONS.md`, entry 21, in place of entry 9)._

A provider sees everything its service sees: the keys provider sees every key typed, the picker every candidate (file
names, note titles), the recovery provider every unsaved document. So the access is given for one service at a time, and the prompt says what its
provider sees. In-process confinement protects against accidents, not against hostile code, and the prompt does not promise more.

A part names the service in its manifest, `(provides (service picker))`, and the person allows it or not ([KERNEL.md](KERNEL.md) §9). Rackmac's own provider for each service is a shipped part or the
window's program, and is there when nothing else answers. Entries of a part run under the same invoker as everything else, with the grants of that part.

## 6. What the kernel keeps, whatever is in the slots

These hold with any provider in any slot, because the kernel implements them and no service can intercept them:

1. **Stop is not a key binding.** The kernel reads the Stop key (Escape, and Cmd-. on macOS) before the keys service
   and stops the running command (KERNEL.md, the command loop). The keys service can bind Escape for other uses only
   when no command is running.
   **As built (2026-12-24, `rackmac-shell/stop.rkt`):** the window hears Cmd-. (Ctrl+. elsewhere) and Escape before any element or binding. Cmd-. is taken; Escape stops
   and goes on to what else it does. A binding for Cmd-. is ignored. Help > Stop the Running Command and the restart in safe mode are in a menu that no
   service arranges. A command begun by a key, a menu or Find a Command holds the window for a quarter of a second at most, so that Stop can be reached.
   Typing in a text waits about a frame (#932): what is not made by then is shown at once, made in its turn, and moved past what others changed meanwhile.
   Typing in a table of a note, Rename Heading and Replace in All Notes do the same (#1007). **Not yet:** in a Word document, a sheet and the other kinds that a part shows
   (`document-pane.rkt`) a key waits for a quarter of a second at most, but what it did is seen only when it is made. And only the main window hears Stop.
2. **Typing never waits on a provider.** Hot operations (`#:hot`) have a deadline; a provider that
   misses it gets a strike and the default answers the keystroke.
3. **The shipped Explain is always reachable.** The command "Explain (Rackmac's own)" uses the default Explain
   provider whatever is in the slot, so a replaced Explain cannot hide a replaced service. Explain's data (who
   defined, wrapped, bound and set what) is the kernel's description data, not the provider's.
4. **Safe mode.** Holding Shift at launch, or `--safe`, starts with every slot at its default and no extension
   loaded (#134).
5. **Atomic writes.** Save and recovery decide when and what to write; the write itself is the kernel's primitive
   `write-file-atomically` (a path capability and bytes: temporary file, flush, rename; #865). A provider cannot write a document's file any other way.
6. **Every service presents as text.** Every `view` a provider returns is a presentation, so Find, Copy, Select All,
   accessibility and the test handle work on it (PRESENTATIONS.md, rally #120). One test checks every registered
   provider's views (§9).

## 7. The catalogue

Each entry gives the service's job, the entry kinds it reads, the state it owns, its operations, the default, what
replacing it means, and the code and issues it absorbs. Operations are listed by name and shape; their contracts are
fixed in each contract module during Core 2, at version 1.0. Every contract also has `adopt` (§4.2), not repeated
below.

### 7.1 Asker and reporter: the two services the kernel calls

The kernel itself calls only these two services and key resolution (§7.3); everything else in this catalogue reads
the kernel's registry and transaction stream and is called by the shell, commands and extensions (KERNEL.md).

**Asker.** Fills a command's missing arguments before its body runs; a body never asks in the middle of a run.

| | |
|---|---|
| **Entry kinds read** | the command's declared arguments and their presentation types (KERNEL.md, commands); `candidate-source` entries (§7.2) |
| **State** | the command being prepared, the arguments given so far, the one being asked, `extra` |
| **Operations** | `ask` (a command call with missing arguments and the context to a state), `step` (state and an event to state and outcome: a completed call, cancelled, or still asking) |
| **Default** | for an argument whose presentation type has candidates, the picker (one stage per argument, as `pick-stages` does today); for text and numbers, the picker's field as a typed stage; for a long form, a form view. A value already on screen that fits is offered first. |
| **Replacing it means** | another way to ask: always a form, a command line with typed arguments |
| **Absorbs** | COMMAND-ARGS-DESIGN.md's asking, `current-answers` (tests answer through a test asker), `input.rkt` |

**Reporter.** Turns errors, slow work, strikes and failed loads into entries of the Activity list (the messages in
the workspace value) and the message area.

| | |
|---|---|
| **Entry kinds read** | none |
| **State** | the Activity entries kept, `extra` |
| **Operations** | `report` (state and a report value: kind, owner, blame, message, a definition site, to state and the message to show now, if any) |
| **Default** | one line in the message area for what needs the person now, every report kept in Activity with its blame and a link to Explain |
| **Replacing it means** | quieter or louder reporting, reports grouped by extension |
| **Rule** | the reporter's own failures are reported by the default reporter, which cannot be replaced for that purpose |
| **Absorbs** | `hook.rkt`'s `report-error!`, `extension-budget.rkt`'s reports |

### 7.2 Picker

**Built on 2026-12-24, smaller than this section:** the provider is a part that is given titles and a way to answer, and gives a view
(`rackmac-shell/picker.rkt`). It never sees the values, or that they are commands. Find a Command and the asker use it, one value at a time.
It asks the window which candidates go with what is typed, and tells it which one is highlighted (`picking`, in `entries.rkt`). A `matcher` is given what
is typed and all the titles, and gives a number or `#f` for each: one call for a whole list, since each call into a part costs (`matching.rkt`). A right
click on a row, or Shift-F10, Control-Return or the menu key, offers the commands that take what it stands for, and the picker stays.
Annotators, late rows and stages are not there, nor picking several; and the rows of Find a Command have no menu, since no presentation type stands for a command.

Choosing one or more values from many: the command palette, Quick Open, switching documents, choosing a Language,
the cheat sheet, and every command argument that names a presented value (`KERNEL.md`, commands). It is the first
service built (#841).

| | |
|---|---|
| **Entry kinds read** | `matcher`: a pure `(-> string? string? (or/c #f match?))`, a score plus highlight ranges, chosen by the setting `picker.matcher`. `annotator`: per presentation type, a value to a short text column (file size, a note's folder, a command's key). `candidate-source`: a named producer of candidates for a presentation type (open documents, recent files, headings). |
| **State** | the request, the query, the candidate list (a `treelist` of presented values), the highlighted row, the stage, `extra` |
| **Operations** | `open` (a request and context to a state), `step` (state, event, context to state and outcome: keep going, chosen values, cancelled, or a command to run on the highlighted value), `view` |
| **Actions on a candidate** | not a separate registry. A candidate is a presented value, so the commands declared for its presentation type apply to it (ARCHITECTURE.md §2.3). The picker shows them on a key (Tab by default) and runs one on the highlighted value without closing the picker's stage. This is what #841 asked for, from the presentation model rather than a list of its own. |
| **Large sources** | a `candidate-source` returns a sequence; the default reads it on a snapshot worker in chunks and shows rows as they arrive, so typing in the field never waits for a source |
| **Default** | today's `rackmac/picker.rkt` behaviour (fuzzy matcher, columns, footer, stages), drawn as an overlay in the main window rather than its own window (#773) |
| **Replacing it means** | a different way to choose: a vertical list under the prompt, a grid, a full-screen chooser. Every source, matcher, annotator and command keeps working. |
| **Absorbs** | #841, #773; `picker.rkt`, `quick-open.rkt`, `fuzzy.rkt`'s ranking (which becomes the default matcher), `list-search.rkt` |

The Emacs ecosystem maps onto it one to one: the picker provider is Vertico, a matcher is Orderless, an annotator is
Marginalia, commands on a presentation type are Embark, and commands that call `pick` with a source are Consult.

### 7.3 Keys

Turning input events into commands: key bindings, sequences of keys, modes of input. The kernel calls it, through
`service-ref`, for every key event that Stop (§6) does not take; it is built on the kernel's scope resolver, which
chooses among bindings.

| | |
|---|---|
| **Entry kinds read** | `key-binding`: a key or key sequence, a command name and arguments, a scope. `key-preset`: a named set of bindings (Rackmac's, and later others), chosen by the setting `keys.preset`. |
| **State** | the pending key sequence, the input mode (a symbol the provider defines; the default has one), `extra` |
| **Operations** | `step` (state, key event, context to state and outcome: run a command with arguments, insert text, pending with a hint of what can follow, or unbound), `hint-view` (what to show while a sequence is pending) |
| **Hot** | `step`. It runs on every keystroke. |
| **Not its job** | Stop (§6); input-method composition, which Rally's text view finishes before a key event is made; text insertion itself, which is a transaction from the kernel's text kind |
| **Default** | chords, sequences and the shipped preset as today's `keymap.rkt`, `keymap/` and region keymaps (now scoped bindings) |
| **Replacing it means** | modal editing, a different chord style, another platform's conventions. A preset is data (bindings); a provider is behaviour (how events become commands). |
| **Absorbs** | `keymap.rkt`, `event-key.rkt`, the keymap layers and region keymaps (REGION-KEYMAP-DESIGN.md), part of #892 |

"No Emacs compatibility preset ships" (carried-over decision of 2026-10-10) is unchanged: the service makes one
possible as an extension; Rackmac does not ship it.

**As built (2026-12-24, `rackmac-shell/keys.rkt`, `rackmac-parts/keys`).** The service has no `step`. It is a procedure of a state and the rows of keys that are
bound where the person is, and gives **what every key does from there, as data**: a hash from a key to a `key-step`, which has the row to run, the next
state and a hint for the status line. `'other` stands for all keys that type or move, so modes are possible. The window asks again when the state or
the bindings change, and never at a key: no code of the part runs between a key and its command, and a slow part cannot make typing slow. What this
gives up: a provider cannot decide by something that changes at each key, such as the time between two. A row of keys and a preset may name only
commands that their owner may run, as a key binding (KERNEL.md §9.1). What the person gave to commands is the setting `keys.own`, a line for each command,
and not entries of the person's: a line also says that a command has no key, and holds wherever the command does (`rackmac-shell/own-keys.rkt`, `shortcuts.rkt`). Without the part, the single keys work and rows of keys do not.

### 7.4 Menus

The menu bar and context menus, drawn from command declarations.

| | |
|---|---|
| **Entry kinds read** | `menu-item` (a command, a menu, a group, an order), `menu` (a title, an order, a scope), `menu-group-scope`. Command declarations with `#:menu` make `menu-item` entries. |
| **State** | none beyond `extra`; the menus are a pure function of the registry and the context |
| **Operations** | `menu-bar` (registry and context to a menu tree value with stable ids), `context-menu` (a presented value and context to a menu tree: the commands for its presentation type, then the surface's own items) |
| **Drawn by** | Rally. The menu tree is an immutable value of `action`s (rally's action value, ARCHITECTURE.md §5); the macOS host puts it in the system menu bar, the GTK and Windows hosts in Rally's drawn bar, and each reconciles by id. |
| **Default** | today's `menu-model.rkt`, `menu-registry.rkt` and `context-menu.rkt` (already data) |
| **Replacing it means** | a different arrangement of the same commands: fewer menus, a ribbon-like grouping, a menu built from usage |
| **Absorbs** | part of #892; #836 (right-click menus) |

**As built (2026-12-24, `rackmac-shell/menus.rkt`, `rackmac-parts/menus`).** The provider gets no registry and no context: it is told what there is, as `offered` values
with a number each, and gives an arrangement of those numbers, lines and menus. The window makes Rally's actions from that. So a part that arranges the menus can
neither run a command nor add one, and needs no grant for those it arranges; an arrangement with a number that was not offered is refused, and the plain one
is shown. It is asked when what is offered changes. A `menu-item` names a command that its owner may run, or something of the window's own (the documents'
entries, the panels, Cut and Copy). There is no `menu-group-scope` and no `#:menu` in a command declaration. After the arrangement the window adds
the Help menu with the ways out (§6). Without the part, everything is there in its order, without lines.

### 7.5 Toolbar

| | |
|---|---|
| **Entry kinds read** | `toolbar-item` (a command, a group, `#:document?`, `#:edits?`, an icon), `toolbar-group` (an order, a scope) |
| **State** | the overflow state, `extra` |
| **Operations** | `items` (registry and context to the ordered, grouped item values that apply now), `view` |
| **Default** | today's `toolbar.rkt` rules: a group for another kind of document is hidden, the start screen shows only items with `#:document? #f`, a read-only document drops `#:edits?` items, a command's condition dims |
| **Replacing it means** | a different bar: icons with labels, a ribbon, none |
| **Absorbs** | `toolbar.rkt`, `toolbar/`, part of #892 and #836 |

**As built (2026-12-24, `rackmac-parts/menus`, which provides both).** A procedure that arranges the buttons, as for menus. It has no `view`: a provider orders, groups
and leaves out buttons, and cannot draw the bar another way. There is no `toolbar-group`, `#:document?` or `#:edits?`; a button's scope and its
command's condition decide.

### 7.6 Status

| | |
|---|---|
| **Entry kinds read** | `status-segment`: a name, a function from context to text or `#f` (hidden now), a command to run on click, a hint, a priority, `#:after` |
| **State** | the message area's current message and its history (read from the kernel's messages in the workspace value), `extra` |
| **Operations** | `segments` (registry and context to the ordered segments that fit a width), `view` |
| **Hot** | `segments`, and each segment's function: they run after a keystroke. A slow segment gets a strike against its owner, not against the status provider. |
| **Default** | today's `status.rkt` ordering and dropping rules |
| **Absorbs** | `status.rkt`, `rally-bars.rkt`'s status part, part of #892 and #836 |

**As built (2026-12-24, `rackmac-parts/menus`; #955).** One procedure. It is given the names of the segments that say something now, in their order, and gives those to show. It is asked
when there are other segments and not when one says something else, so not at each key. `message` has the room that is left and cannot be left out: the newest message
stands there for 8 seconds, or 30 when it is a warning or an error, with a Details button that opens the Activity Log. There is no `view`, `extra`, hint or
priority, and nothing is dropped in a narrow window but buttons, which go into a menu at the end; the message is cut first.

### 7.7 Panels

Side panels, the Library sidebar's sections, panel dialogs: views of presented values that sit beside documents.

| | |
|---|---|
| **Entry kinds read** | `panel`: a title, a place (`right`, `sidebar`, `bottom`, `dialog`), a value source (a function from the workspace value to a presented value), a view description (rally C3, views as data) or, for trusted code, a view procedure |
| **State** | which panels are shown, where, and at what size: a part of the dock layout value in the workspace, so panel layout is undoable and restored with the session |
| **Operations** | `place` (panel entries and the current layout to a new layout), `view` (a panel and its value to a view) |
| **Default** | panels placed by their declared place; the Library sidebar hosts `sidebar` panels between Folders and the Outline |
| **Replacing it means** | a different arrangement: everything in one sidebar, tabs instead of stacked sections, floating panels |
| **Absorbs** | #894, #774, #775, #844; `panel.rkt` (its descriptions become `panel` entries), `panels.rkt`, `sidebar-slot.rkt`, `start-slot.rkt` |

A confined extension's panel is always a view description (data), never a procedure: that is how it shows a surface
without holding code that touches the window.

**As built (2026-12-24, `rackmac-shell/panels.rkt`, `outline.rkt`, `folders.rkt`; `rackmac-parts/panels`, `outline`, `folders`).** Three services, each
provided by a part that comes back when it is ended.

- **`panels`**: `place` (a name, a place and the layout, to a layout) and `view` (a `panel-request` to a view). The provider is given the words of the rows
  and never what they stand for, so it draws and no more. Find, Copy, Select All, the menu of a right click and the commands are the window's, in every
  panel, whoever draws it. So a panel is always there as text, and each row is also the object behind it, which commands take.
- **`outline`**: from (level . title) of each heading to rows. It is asked when one of those changes, and not at each key; the window knows where the
  headings are and which one the caret is under.
- **`folders`**: from grants to read the folders that the person added, to rows, which it gives from a thread of its own. Picking the folder in the
  system's dialog is the approval. A row's value is a grant for that one file or folder, and ends when the folder is removed from the list.
- **`today`** (`note-tasks.rkt`, `rackmac-parts/today`; #899): from the open tasks of all notes, as plain data with the days until each is due, to rows. The window reads the notes, changes
  them and knows which row is which task, so its provider needs no grant.
- **`calendar`** (`month-panel.rkt`, `rackmac-parts/calendar`; #1020): from a `calendar-request`, whose signals have the month that shows, how many things each of its days has, today and the day that was chosen, to a view. The window counts
  the tasks and the appointments and shows a day in Today; the part draws the month and has its keys.

A `panel` has a type for its rows, or a procedure that gives one for each row; opening a row runs the type's default command, and a row whose type has none
shows or hides what is below it. Not as above: which panels show is kept with the session but is not undoable; there is no place `dialog`; the panels of a
side are tabs, not stacked sections; and the part `panels` draws with elements, with the grant `(view elements)`, not with a view as data. The kernel makes
new grants for the folders at each start, from paths that the window keeps in Rally's settings. A folder is looked at when its panel first shows, when a file
in it is opened or saved that is not listed, on Refresh Notes Folders, and when another program adds, renames or deletes something in it.

New Note, Rename Note and Delete Note (#976) are commands of the window's, in the menu of a row. The part has no share in them and still has grants to read only. A
part of the person's can take one's place with `(replace (command new-note))` and the like, and needs `(folder <path> read-write)` for the folders it writes in. Each run
of Rackmac's own has a grant to write in the one added folder, which ends with the run. A name has to be good on macOS, Windows and Linux (`file-names.rkt`). A
note that is open keeps its tab, its unsaved text and its Undo when it is renamed. Delete asks, and uses the system's trash; where that fails it asks again, and then deletes for good.

Timed without a window (`rackmac-shell/bench/panels.rkt`, 300 headings, 1,000 notes): the outline adds 3 to 5 ms to a key, of which 1.8 ms is reading the
headings from the note's look; the folder panel adds under 1.5 ms; a part that is ended is back in 10 to 25 ms.

A part of the person's can have a panel, menu items, buttons, a part of the status line and lines in Settings too (#975): [ELEMENTS.md](ELEMENTS.md) §6 has what each
needs. A panel shows rows or a view of the part's own. Which panel is where, and Show or Hide, work the same for both; Find and Copy are for rows.

### 7.8 Settings pages

| | |
|---|---|
| **Entry kinds read** | `setting` (kernel: a name, a contract, a default, a scope, a title, help, a group), `settings-group` |
| **State** | the page shown, the search text, `extra` |
| **Operations** | `page` (registry, the settings value and context to a form view), `edit` (a form event to a settings transaction) |
| **Rule** | the settings file, `settings.rkt` in `#lang rackmac/settings`, stays the text presentation of the same value (carried-over decision of 2026-10-17: parsed, never evaluated). A page and the file are two presentations of one value, so an edit in either shows in the other. |
| **Default** | a searchable page grouped by extension and group, with every setting's scope visible and editable |
| **Replacing it means** | a different editor for the same settings: a single list, a guided setup |
| **Absorbs** | the settings window in `settings/` |

The `services.*` settings appear on this page under "Services", one choice per service, with each registered
provider's title, owner and description.

### 7.9 Save and recovery

When to write, what to keep, and how to restore after a crash or a restart. One service, because autosave, recovery
snapshots and session restore are three policies over the same two kernel facts: the transaction stream, and the
kernel's atomic write.

| | |
|---|---|
| **Entry kinds read** | `restorer`: per document kind, how to reopen a recovered value (for kinds whose `gen:document` decode is not enough) |
| **State** | per document, the last saved and last snapshotted versions and the next due time; the retention policy; `extra` |
| **Operations** | `on-commit` (state and a committed transaction's summary to state and write requests: snapshot this document, delete that snapshot), `on-quit` (state to write requests and a session value), `recover` (the snapshots found at launch to offers), `restore-session` (a session value to workspace transactions) |
| **Runs on** | a worker, from snapshots. Write requests are carried out by the kernel; a provider never holds a file handle. |
| **Default** | today's rules (debounced autosave by `autosave-interval`; snapshots under the config folder, never beside the person's files; a save or Don't Save deletes the snapshot), plus #869's retention period, a Clear Recovery Data command and a warning when autosave keeps failing |
| **Replacing it means** | a different policy: save on every pause, keep versions, keep recovery in another place |
| **Absorbs** | #893, #869; `recovery.rkt`, `backup-restorers.rkt` (as `restorer` entries), `saving.rkt`'s policy part |

The recovery folder is out of every extension's reach except this service's provider (TRUST.md, private data), and a
confined extension cannot provide this service (§5).

### 7.10 Explain

"What is this, and who changed it": for a command, key, setting, hook, service, presented value or registry entry,
every extension that defined, wrapped, bound or set it, where in its source, with what contract.

| | |
|---|---|
| **Entry kinds read** | none of its own. It reads the kernel's description data: every registry entry's owner, definition site, contract, scope and wraps, and the transaction log's record of who set what. |
| **State** | the subject, the history of subjects (back and forward), `extra` |
| **Operations** | `page` (a subject and the description data to a page value) |
| **Page** | a document value with a text presentation, so it can be searched, copied and saved; links in it are presented values (a definition site opens the source, an entry opens its own page) |
| **Default** | today's `describe.rkt` records and the Explain extension's page, extended to services: the provider in each slot, who set the slot, the providers offered, strikes, refusals |
| **Replacing it means** | a different explanation: a graph of who wraps what, a tutorial style |
| **Kernel rule** | §6 item 3: the shipped Explain stays reachable |
| **Absorbs** | `describe.rkt`, `show-definition.rkt`, `cheatsheet.rkt`'s data, the A4 Explain work |

### 7.11 Recording

Recording what the person does and playing it back: keyboard macros, done as data.

| | |
|---|---|
| **Entry kinds read** | none of its own; it reads the kernel's command and transaction log |
| **State** | whether recording, the recording in progress (a list of command calls with their argument values, and typed text as text transactions), saved recordings, `extra` |
| **Operations** | `start`, `stop` (state to state and a recording value), `play` (a recording and context to commands to run, through the command loop, so Stop and undo work on a playback), `as-racket` (a recording to a Racket module's text) |
| **Default** | records commands and typing; plays back; shows a recording as Racket; saves it as a command |
| **Replacing it means** | another notion of a recording: recording at the level of intentions, recording across documents |
| **Absorbs** | #839; rally #122 to #124 |

## 8. Performance

A front function costs one lookup in the immutable registry, the scope resolver, the invoker and a contract check.
Rules that keep that small:

- **Hot operations have first-order contracts.** An operation marked `#:hot` may not take or return a higher-order
  contract that wraps a procedure on each call; `define-service` refuses one at compile time.
- **Slot resolution is cached per scope key** and invalidated by any transaction on a `services.*` setting or on the
  provider entries; the cache is a value in the registry box, not a mutable table.
- **The keystroke benchmark covers the services.** The kernel's typing gate (#870) runs with the default keys and
  status providers in place, and with a test provider that sleeps, to show that a slow provider costs a strike and
  not a late keystroke.

## 9. Tests

Each is a rackunit suite that needs no window; the provider contracts are what make that possible.

| Test | What it holds |
|------|---------------|
| Contract conformance | every registered provider, default or not, satisfies its service's contract; run over the registry, so an extension's provider is covered when its extension's tests load it |
| Swap preserves state | for each service, a property test (rackcheck) generates states, swaps the default for a test provider and back, and checks the state the service defines is unchanged |
| Fallback | a provider that raises, breaks its contract or sleeps gets strikes and is set aside at the limit; the default answers every failed call |
| Unload | after loading and unloading an extension that provides a service and set its slot, the registry equals what it was before, and the slot resolves to the default |
| Install refusals | a wrong version, a missing operation, a confined extension's provider: each refused, each listed in Explain |
| Kernel rules | §6: Stop works with a keys provider that binds Escape; "Explain (Rackmac's own)" works with a replaced Explain; safe mode starts with defaults |
| Text presentation | every provider's views present as text (with PRESENTATIONS.md's test over every surface) |
| Picker first | #841's check: a test extension adds a matcher and an annotator, and the commands for file rows run on the highlighted row without closing the stage |

## 10. What this replaces

| Today | After |
|-------|-------|
| `services-api.rkt`: a re-export of shell functions (current document, find buffer by path, store) | gone. Its name meant "what a feature takes from the shell"; those become kernel functions over the workspace value (KERNEL.md), and "service" now means this document's layer 1 |
| Slot modules: `sidebar-slot.rkt`, `start-slot.rkt`, `rally-bars.rkt`, `rally-host.rkt` | service slots in the registry |
| Separate registries in `toolbar.rkt`, `status.rkt`, `menu-registry.rkt`, `panel.rkt`, `keymap.rkt` | entry kinds in the one registry, read by their service |
| The shell parts of `UI-DESIGN.md` | this document, and Rally's `DESIGN.md` for what is drawn. Its product decisions (look, light and dark, the two Markdown views, toolbar, shortcuts, menus, start screen, feedback) are in [PRODUCT.md](PRODUCT.md), "The interface". `UI-DESIGN.md` was deleted on 2026-12-21; git history keeps it |

## 11. Not services, and candidates for later

| Part | Why not a service in version 1 |
|------|--------------------------------|
| The shell (window, dock, tabs) | it is the view of the workspace value (ARCHITECTURE.md §2.1); its layout is a value that the panels service and commands change. Making the whole shell replaceable is a later question, after the walking skeleton. |
| Find | it works through every surface's text presentation, so its logic is kernel and presentation; its bar could become a service later |
| Theme | appearance is Rally's (tokens, light and dark); a theme is data, not behaviour |
| Messages and notifications | the message area is part of the status service in version 1; a notifications service is a candidate once there are notifications that are not messages |
| Spelling, completion at point | features of document kinds and extensions, using entries; completion at point may become a service with the picker's matchers |

A new service is added the same way as these: a contract module, a default, a row in this catalogue, and an entry
in `DECISIONS.md` when the owner approves it.

Since 2026-12-26 there is also the service `assistant` (`rackmac-shell/assistant.rkt`, [ASSISTANT.md](ASSISTANT.md)). A part that may call it can read the conversation and ask the model with what is in the
documents. What the assistant may do stays with the shell: no provider or caller of the service can raise its level or answer for the person.

## 12. Order of work

Core 2 builds the service mechanism (`define-service` over the kernel's `service` kind, slots chosen by settings, the
swap, strikes) with the picker as the first service and the asker on it, the reporter beside them, then menus, keys, toolbar and status (#892), save and recovery (#893), panels (#894), Explain and
recording. Each service is done when its row of §9 passes headless and the walking skeleton uses it.

## 13. Decisions

| # | Question | State |
|---|----------|-------|
| 1 | Who may provide a service (§5) | decided 2026-12-23: code that was given access to that service (entry 21); before that, trusted code only |
| 2 | The slot is a setting; registering a provider only offers it (§3.1) | this document's choice; the owner can overrule at signature |
| 3 | Actions on a picker candidate are the commands for its presentation type, not a separate registry (§7.2) | this document's choice; follows from ARCHITECTURE.md §2.3 |
| 4 | Stop, the shipped Explain, safe mode and atomic writes are kernel rules no provider can change (§6) | this document's choice |
| 5 | Which services allow which scopes (§3.2) | this document's choice |
