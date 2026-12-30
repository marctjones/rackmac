# The kernel

_Status: signed by the owner on 2026-12-21 (issue #872, milestone Core 0). It specifies the kernel that
[ARCHITECTURE.md](ARCHITECTURE.md) adopts ([DECISIONS.md](DECISIONS.md), entry 1). Stage 1 (milestone Core 1) built it
as `rackmac-kernel/`, and this page was corrected where building it showed a gap; §15 lists those corrections with
their reasons. Its manual, `rackmac-kernel/scribblings/`, has every public binding with a running example. Where this
page and an older design note disagree, this page wins, except where a sentence on this page still says the kernel knows nothing of a document: that sentence is no longer the design. The kernel holds documents, names, and Stop. The five notes it replaced (`COMMAND-ARGS-DESIGN.md`,
`COMMAND-CONTEXT-DESIGN.md`, `REGION-KEYMAP-DESIGN.md`, `EXT-LOADER-DESIGN.md`, `TEXT-API-DESIGN.md`) are deleted; §12
carries every condition of theirs that outlives the old core, and git history keeps them._

The kernel is the eight concepts of ARCHITECTURE.md §2 as code: one package, no GUI, a contract on every public
binding. The kernel holds documents, names, and Stop. A part’s code runs as that part, with the grants it was given. This page gives each public binding its contract, with Racket sketches. The sketches are the shape, not the
final text; a name in them may change in stage 1, and the change is made here first.

Neighbouring specifications, each written beside this one:

| Specification | Owns | This page uses from it |
|---|---|---|
| `PRESENTATIONS.md` | `gen:presentable`, `present-text`, `text->value`, presentation types, `presented`, `address`, the context's `subject` | `presentation-type?`, `presentation-type-accepts?`, `subject?` |
| `TRUST.md` and `SECURITY.md` | the policy (its four layers are replaced by parts and grants, §9), the manifest, consent and content pinning, the capability broker and the kinds of capability, `#lang rackmac/extension`, Run Selection, places for hostile code | the policy that `owner.rkt` enforces |
| `SERVICES.md` | the catalogue of replaceable services, one contract each | the three services the kernel calls (§7.6) |
| `DATA-IDIOMS.md` | which Racket data structure for what | the conventions of §2 |

## 0. How to read the binding tables

Each binding has a **tier**:

- **E**: the extension API. `rackmac/api` re-exports it, and a part may use what `private/part-doors.rkt` lists.
- **S**: services and trusted code. Exported by the kernel's modules, not by `rackmac/api`.
- **K**: kernel-private. In `rackmac-kernel/private/`, listed here only where its behaviour is part of the contract.

Contracts are written as they go in `contract-out`. `document-number?`, `owner?` and the other predicates are the kernel's own.

## 1. The package

**Name:** `rackmac-kernel` (owner, 2026-12-21; DECISIONS.md, entry 15).

```
rackmac-kernel/
  info.rkt
  main.rkt            ; re-exports the public modules
  value.rkt           ; 1  Value: document kinds, what is known of an open document, the workspace
  presentation.rkt    ; 3  Presentation: gen:presentable (PRESENTATIONS.md)
  presented.rkt       ; 3  presented, address, subject
  presentation-type.rkt ; 3  presentation types
  presentations.rkt   ; 3  richer presentations, as registry data
  command.rkt         ; 4  Command: define-command, arguments, context, invocation, recording steps
  registry.rkt        ; 5  Registry: the registry value, kinds, entries, wraps, services and their kept values
  scope.rkt           ; 5  Scope: scopes, the scope chain, resolve, settings, keys
  owner.rkt           ; 6  Parts and grants: owners, unloading, limits, exceptions
  files.rkt           ; writing a file whole, for the program that has the person's documents (§7.6.2)
  loader.rkt          ; 6  loading a part in its compartment (§9.4), approvals, the start and safe mode (§9.6)
  window.rkt          ; for the program with the window, and not in main.rkt: libraries for parts, and a part's code on the window's thread (§9.7)
  part/               ; the part language, and the libraries as a part gets them (REDESIGN.md §3.5)
  hook.rkt            ; 7  Time: hooks
  time.rkt            ; 7  Time: the command loop, Stop, budgets, tasks
  private/            ; the implementation, with plain provides; the public modules put the contracts on
  scribblings/        ; one Scribble manual, a section per concept
  tests/              ; rackunit and rackcheck, headless
  bench/              ; loading, crossing into a part, a cell; the time of a key is in rackmac-shell/bench/key.rkt (§10.2)
```

**It may require:** `racket/base`, `racket/contract`, `racket/generic`, `racket/match`, `racket/list`,
`racket/treelist`, `racket/set`, `syntax/parse` (for its macros), `rackcheck` in tests, and the text package
([DECISIONS.md](DECISIONS.md), entry 4: the rope and edit model, `rally-text` in Rally's
repository). The tree requires that package. REDESIGN.md §3.2 says the kernel requires nothing of Rally. Which sentence stands waits on Marc (#1048). For the network door (§9.5) also `racket/tcp`, and `openssl`, which is loaded when a part first makes a connection with TLS. **It never requires** the rest of Rally, `racket/gui`, `racket/draw`, `racket/class`,
`ffi/unsafe`, or any `rackmac` module. A layering test over every module of the package holds this (#878).

**Module order.** A public module requires only modules of `private/`, and only `main.rkt` requires a public one. The
modules of `private/` are in one order, listed in `tests/layering-test.rkt`, and each requires only modules before it:
from `presentable`, `value` and `registry` up to `loader` and `start`. Only `part` requires anything of `part/`, whose language requires `compartment`. A new module takes a place in that list.

## 2. Conventions

These follow the idiomatic-racket rules and `DATA-IDIOMS.md`, and each has a check.

1. **Every exported binding is under `contract-out`**, with a real contract. Exceptions are named one by one in the
   contract test's list, each with its reason. The only reason accepted is a measured cost on a hot path, as
   TEXT-API's three text readers were (§12.5). Struct predicates and accessors are exported through
   `struct-out` inside `contract-out` with field contracts; constructors are never bare.
2. **Values are immutable.** Structs are immutable and `#:transparent` unless they hide a representation (then
   `#:authentic`, with `gen:equal+hash` where equality matters). **A struct whose fields say who did something, or what
   someone may do, is opaque and `#:sealed`** (`context`, a grant, a handle, a commit): `struct-info` on a transparent one,
   or a subtype of an open one, hands any code a constructor. No mutable struct field and no `set!` outside the four
   boxes of rule 3.
3. **The kernel holds exactly four pieces of mutable state, and one box in each kept cell:** the registry's box (§6.1), the
   log of runs (§10.1), the invoker's log of strikes and recent reports (§9.2, §7.6) and the calls on the window's thread that are watched (§9.7). A kept cell holds the value of a
   service while its part is replaced (`private/cell.rkt`, [REDESIGN.md](REDESIGN.md) §3.12). The kernel holds the open documents, and reads them.
   Owners hold no mutable state: what an owner registered is found in the registry by its owner field (§9.3).
   `tests/layering-test.rkt` reads the modules and fails on any other `set!`, `box`, mutable hash or mutable struct field.
   (The loop's queue is the argument of a thread's loop, §10.1.)
4. **Ambient context is a parameter**: the owner, the run, the answers a test supplies. The parameters are private; what
   is public reads them (`current-owner`, `current-run-id`) or binds one for a call (`call-with-answers`). Never a
   module-level variable.
5. **Errors** are raised with `raise-argument-error` and its relatives, or by contracts. The kernel defines
   `exn:fail:kernel` and three subtypes: `exn:fail:kernel:unknown` (no such entry), `exn:fail:kernel:refused` (a filter refused, or a grant is missing),
   `exn:fail:kernel:owner` (an owner's code failed; it holds the owner and the cause).
   Cancel and Stop are not `exn:fail` (§7.3, §9.3).
6. **Every public binding has a Scribble entry with a running `@examples` block**, and a test checks that each
   export of each module has one (#878).
7. **Tests need no window.** Every module has `(module+ test ...)` cases or a file under `tests/`, and the
   invariants in §11 have rackcheck properties.

## 3. Value (`value.rkt`)

The kernel holds the documents. What is here is how a kind of document is described, what is known of an open one, and one
value that says what is open and how it is arranged. A part reads a document through the grants it was given.

### 3.1 Names of documents

An open document is named by a positive whole number (`document-number?`), which the kernel gives when it is opened and gives to no other
while Rackmac runs. It does not survive a restart; recovery and recordings name a document by its source path (`SERVICES.md`,
recovery). A **root** (`root?`) is what an address starts from: such a number, or `'workspace`.

### 3.2 A document's value

It is any immutable value that can be shown as text (`gen:presentable`, `PRESENTATIONS.md`). It implements nothing else: its kind has the
functions that read and write a file. So a kind can be made of a library's own values, as text is of `rally-text`'s documents.

### 3.3 Document kinds

A document kind is a registry entry of the built-in kind `document-kind` (§6.4). The manual has `make-document-kind`'s contract.

| Field | What it is |
|---|---|
| `name`, `doc` | a symbol, and a paragraph for Explain |
| `parent` | the kind this one is a case of, or `#f`: `markdown`'s is `text` |
| `value/c` | a flat contract: what a value of this kind is |
| `decode`, `encode` | from bytes, with the file's path when there is one, and to bytes. Pure: they do no reading or writing. `decode` may give a string instead: why the file cannot be shown; so may the `encode` of a kind with `keeps-file?`: why it cannot be written |
| `keeps-file?` | whether a value does not say all that is in its file. Then the bytes and what they were read as stay in the document's record, as its `origin`; `encode` also gets the bytes; and a document that is as it was read is saved as those bytes |
| `read-only?` | whether it can only be shown. The kernel then refuses every change but one with the purpose `background` |
| `empty` | makes a new, empty document |
| `files` | the names of its files, as patterns: `'("*.md" "*.markdown")` |
| `examples` | values, for the check below and the one test over every kind |
| `round-trip` | `'exact`, or `'lossy` for a kind that cannot give back the same file |
| `methods` | for a kind that a part defines: its functions by name (§9.4) |

`make-document-kind` checks the empty value and each example: it satisfies `value/c`, it can be shown, and what is decoded from its
bytes shows the same text and, unless the kind is lossy, encodes to the same bytes. With `late?`, for a kind
whose reader is loaded when first used, the empty value is made and checked when one is asked for. Registering the kind is what makes it exist.
`kind-ancestors` gives the kind and its parents, nearest first (`'(markdown text)`). The scope chain uses it (§8.2).

### 3.4 What is known of an open document

`document-record` puts together what the service has and what the window knows:

| Field | Whose | What it is |
|---|---|---|
| `ref`, `kind`, `value` | the service's | |
| `version` | the service's | the number of changes it has had |
| `source` | the window's | its file, or `#f` |
| `content-version` | the window's | the version of the last change that was somebody's work and still stands: not one made in the background, nor one Stop took back |
| `saved-version` | the window's | the content version that needs no saving; `#f` when the content is on no disk, as what is recovered after a crash is |
| `modes` | the window's | the modes on in it, most recently turned on first (§8.3) |
| `derived` | the window's | what was computed from it, by name (§10.4). It is no part of the document |

`document-modified?` says whether the content version is not the saved one.

### 3.5 The workspace

One immutable value: `documents` (number to record), `order` (those with a tab), `layout`, `focus`, `views` (view id to `view-state`), `messages` and
`version`. A `view-state` names the document shown, how it is shown (`'text`, `'formatted`, ...), the selection, the scroll position, what is folded and the modes on in
that view.

**Whoever has the window makes it.** The program with the window registers a procedure as the kernel's kind `workspace-source`, and
`current-workspace` asks it. With none, as in a test or a script, the workspace is the open documents with no views. The kernel holds the documents and reads them (`open-documents`).

**Selections live in views, not in documents.** Two panes on one note are two views with two carets on one value. The window moves them past each
change it hears of (`rackmac-shell/workspace.rkt`).

**"Formatted or Source" is a view's presentation, not a document field.** It has one home, `view-state-presentation` (§12.5).

### 3.6 Settings

What the person has set is a text document of the service `settings`, whose provider is a shipped part: `(rackmac-settings 1 (name value [scope]) ...)`.
It is edited, searched and undone as text. After each change the part tells the kernel the lines, and the kernel keeps them as entries of the person's
(`setting-value`, §6.4), which are resolved like all others (§8.4). Each value has to satisfy its setting's contract. What a setting is (name, contract, default,
the scopes it may take) is a registry entry of kind `setting`.

### 3.7 The text kind

The app registers it (`rackmac-shell/kinds/text.rkt`). Markdown notes are a part of their own (`rackmac-parts/markdown`). A part registers one of its own with
`(make-text-kind name #:doc doc #:parent parent #:files files #:examples strings)`, which is all data: its files are UTF-8, and none of the part's code reads or writes them. A text is `rally-text`'s document: a rope with its properties. Its changes, undo and
decorations are that package's too, and parts have them as `rackmac/text` and `rackmac/undo`.

## 4. Changes

The kernel holds the documents. A change is a described step. A part reads a document and changes it through the grants it was given. The built tree still has the services `documents` and `history` (`private/document-services.rkt`), with shipped providers in `rackmac-parts/documents` and `rackmac-parts/history`. That arrangement is what the code does today. It is not a rule that the kernel knows nothing of a document.

### 4.1 A change

A change is a value of the kind's that says what is different; `rally-text`'s `gen:change` has what documents asks of one: apply it, which also gives the change that takes it back, and
move it past another. A part makes a text's with `text-change`; it cannot define a type with that interface, since such a value would run its code in whoever applies it.

### 4.2 Asking for one

| Operation of `documents` | Gives | A part needs |
|---|---|---|
| `(open kind value)` | the number | `(documents change)` |
| `(close document)` | nothing | `(documents change)` |
| `(read document)` | a snapshot: number, kind, version, value | `(documents read)` |
| `(commit-one document base change note)` | the new version, or `#f` | `(documents change)` |
| `(commit edits)` | the new versions, all made or `#f` and none | `(documents change)` |
| `(since document version)` | the commits after that version, oldest first; `#f` when the log no longer has them all | `(documents read)` |
| `(hand document operations)` | a handle | `(documents change)` |
| `(take-back run)` | nothing | the kernel asks this, for Stop |
| `(change-kind document kind)` | nothing; the value stays, and is one of that kind from now on | the shell asks this, when a text's file gets another ending |

`base` is the version the change was made for. `note` is plain data: a `'label` for the Undo menu, a `'purpose` (`'edit`, `'undo`, `'redo`, or `'background` for a
change that is nobody's work and no step of undo), whether it is `'typing?`, which joins the typing just before it, whether it is a `'new-step?` all the same, as the first typing after a save is, and the `'group` it is of: changes of one group that come one after another are one step. **A handle** stands for one document and names the operations it is good for. A
command with an argument of the type `document-handle` gets one for the document it runs in, so a part needs no grant for that.

The kernel's and the shell's own code calls `(call-service 'documents ...)`. `#f` means that the document has moved on in a way the change cannot follow, or that a
filter refused it.

### 4.3 Who made it

A commit says the part that asked, the command's run and the time. The kernel tells the provider these at each call (`call-origin`); the caller cannot say them.

### 4.4 What a commit does

The provider works out the next table of documents and swaps it into the cell whole; when another swap came first it works it out again from what is there then. For each edit:

1. The document must be open.
2. If `base` is not the document's version, the change is moved past every commit since, from the log. If one cannot be passed, nothing is done and the answer is `#f`.
3. The filters see it, and give the same change, another, or `#f` to refuse it.
4. It is applied. The commit has the change, the one that takes it back, and the values before and after.
5. After the swap the listeners are told of the commits that were swapped in, and of no other.

Commits may be asked for on any thread. A swap that began before Stop's fence does not land (§10.3).

### 4.5 One stream of each document's changes

Every change of a document goes through these steps, so everything that reacts to change hears the same commits: undo, Stop, the window, recovery, listeners and
filters. What only the window knows (tabs, carets, scroll positions, the file, messages) is no change of a document; it is the window's own, and is not undone by Undo or by Stop.

### 4.6 Listeners, filters and hooks

```racket
;; kind 'change-filter:   (edit value) -> (or/c change? #f)   ; #f refuses
;; kind 'change-listener: (commit) -> any                     ; after it
```

- Both are registry entries (§6.4), so unloading their owner removes them. Each runs as its owner with its limits, and can be for one document or one kind of them.
- One that raises is reported and passed over: a broken part must not make every document read-only. A part's filter takes `(documents change)`, and a listener `(documents read)` (§9.1).
- A listener that needs to change something asks for another commit. A filter may change nothing itself. Listeners answering each other may be 20 deep.
- **The log** has at least the newest 10,000 commits of each document. It is what lets a change made for an earlier version land, and what a history that is behind reads.
- **Typed hooks** (#884, `hook.rkt`) are two registry kinds: `hook`, a declaration (`hook-spec?`: a name and a
  contract for each argument), and `hook-entry`, a function added to one. `(define-hook file-changed [path path?]
  #:doc "...")` declares, `add-hook!` adds and `run-hook` calls each function under its owner. A function that cannot
  take the arguments is refused when it is added, and a hook is run only by the owner that declared it, a service, the
  person or the kernel. A hook is for events that are not changes of a document (the app started, a file changed on disk). A hook
  name that is not declared when an entry registers is refused, and an entry may register before the declaring
  extension loads only by naming the declaring owner (`#:declared-by`, #722).

### 4.7 Undo

`history` keeps each document's past in its own cell and offers `undo`, `redo` and `steps` (the labels of what Undo would take back, newest first).

- **One command's run is one step in each document it changed**, however many changes it made. A run that changes two documents leaves one step in each.
- **Typing without a pause is one step**, while each change touches the one before and no more than 500 ms pass between them. Typing in two places is two steps.
- A change of the purpose `'background` is no step, and undo moves past it.
- **Undo is a commit like any other**, which says that it is one. The history works the undo out again and compares, so it depends on the commits alone and comes right by hearing them again.
- **Undo and Redo are commands** of the history part. Undo works across both panes of a split (decided 2026-12-13), because the past is the document's, not the view's.
- Closing a tab, the layout and the focus are the window's, and are not undone.

## 5. Presentation (`presentation.rkt`)

The contract is `PRESENTATIONS.md`'s. The kernel's half is what the other kernel modules depend on:

- `presentation-type?` and `presentation-type-accepts?`: a command's argument (§7.2) is declared with a presentation
  type, and the kernel checks a given value against it.
- `subject?`: the context's `subject` field (§7.4) holds one.
- Registration of a document kind (§3.3) checks `presentable?` on each example, and one test calls `present-text` on
  every registered kind's examples (ARCHITECTURE.md §7).
- Presentation types are a registry kind, `presentation-type` (§6.4), so an extension adds one without a kernel
  change.

- `presented`, `address`, `subject` and `text-range` are plain data here, with `present-root`, `resolve-address` and
  `refresh-presented`, because the context, the recording and the filling of arguments use them.

Nothing about drawing or Rally elements is in the kernel; a rich presentation's `#:view` and `#:draw` are procedures it
holds and never calls.

## 6. Registry (`registry.rkt`)

### 6.1 One registry value

The registry is one immutable value in one box. Every extension point is an entry in it.

```racket
(struct registry
  (entries       ; (immutable-hash/c entry-id? entry?)
   by-key        ; (immutable-hash/c (cons/c symbol? any/c) (listof entry-id?)): newest first
   generation)   ; exact-nonnegative-integer?: +1 on every change
  #:authentic
  #:methods gen:equal+hash [...])   ; equal? compares entries, not generation

(struct entry
  (id            ; entry-id?
   kind          ; symbol?: the kind's name
   key           ; satisfies the kind's key/c
   value         ; satisfies the kind's value/c; a procedure is always an owned procedure (§9.2)
   scope         ; scope? (§8)
   owner         ; owner?
   site          ; srcloc?: where it was registered, for Explain and "Set by init.rkt, line 12"
   doc)          ; (or/c #f string?)
  #:transparent)
```

| Binding | Contract | Tier |
|---|---|---|
| `current-registry` | `(-> registry?)` | E: a snapshot |
| `registry?`, `entry?` and accessors | `struct-out` | E |
| `registry-evt` | `(-> exact-nonnegative-integer? evt?)` | S: ready when the generation passes the given one |

**Registry changes are not changes of a document.** They are not undone by Undo; they are undone by unloading their owner.

### 6.2 Kinds are entries

```racket
(struct registry-kind
  (name key/c value/c combine doc role prepare)
  #:transparent)
;; combine: 'resolve (one entry wins by scope, §8), or 'all (every entry applies, e.g. listeners, menu items)
;; role: 'callback, 'commit, 'command, 'service, 'data or 'task: the budget the procedures in its values run under (§10.2)
;; prepare: #f, or (key value) -> value, run by register! after the contract: what a kind checks or completes
```

| Binding | Contract | Tier |
|---|---|---|
| `define-registry-kind` | syntax (below) | E |
| `registry-kind?` and accessors | `struct-out` | E |

```racket
(define-registry-kind status-segment
  #:key symbol?
  #:value status-segment-spec?
  #:combine 'all
  #:doc "A segment of the status bar.")
;; binds status-segment-kind and registers it, owned by the module's owner, when the module is instantiated
```

`define-registry-kind` registers an entry of the bootstrap kind `kind`, whose own entry is the only one the kernel
makes without an owner's load. So an extension defines a new extension point with no kernel change, and unloading it
removes the kind; entries of a removed kind are removed with it, and their owners are told (reporter).

### 6.3 Registering

| Binding | Contract | Tier |
|---|---|---|
| `register!` (syntax, for the site) | as `(->* (symbol? any/c any/c) (#:scope scope? #:doc (or/c #f string?)) entry-id?)`; at a module's level it prints nothing | E |
| `unregister!` | `(-> entry-id? void?)` | E: only the entry's owner, or the kernel |
| `registry-entries` | `(->* (symbol?) (any/c) (listof entry?))` | E: newest first |
| `registry-lookup` | `(-> symbol? any/c (or/c #f entry?))` | E: ignoring scope, newest |

- `register!` checks the key against the kind's `key/c` and the value against `value/c`, and raises naming the
  kind, the key and the owner. It takes the owner from `current-owner` and the site from the caller's
  `srcloc`, which is why it is syntax. **No public binding takes an owner
  argument** (TRUST.md's first property).
- It records the entry on its owner, so the owner's unload removes it (§9.3).
- Procedures in values are wrapped as owned procedures at registration (§9.2), so whoever calls them later runs them
  as their owner.

### 6.4 The built-in kinds

The kernel registers these kinds at start. Services and extensions add more.

| Kind | Key | Value | Combine |
|---|---|---|---|
| `kind` | symbol | `registry-kind?` | resolve |
| `document-kind` | symbol | `document-kind?` | resolve |
| `presentation-type` | symbol | `presentation-type?` (PRESENTATIONS.md) | resolve |
| `command` | symbol | `command?` (§7) | resolve |
| `command-limit` | symbol (the command's name) | `command-limit?` (§7.5) | all |
| `setting` | symbol | `setting-spec?` (§8.4) | resolve |
| `setting-value` | symbol | any, checked against the setting's contract | resolve |
| `key-binding` | key chord (`key-chord?`, §8.5) | `invocation-template?` (§7.7) | resolve |
| `region-provider` | symbol (the region's name) | `(-> any/c exact-nonnegative-integer? (or/c #f (cons/c natural? natural?)))` | all |
| `mode` | symbol | `mode-spec?` (§8.3) | resolve |
| `hook` | symbol | `hook-spec?` | resolve |
| `hook-entry` | symbol (the hook's name) | an owned procedure | all |
| `presentation`, `inline-presentation` | symbol | PRESENTATIONS.md §9 | all |
| `change-filter` | symbol | owned `(-> edit? any/c (or/c #f change?))` (§4.6) | all |
| `change-listener` | symbol | owned `(-> commit? any)` (§4.6) | all |
| `workspace-source` | symbol | `(-> workspace?)` (§3.5): the kernel's only | resolve |
| `service-slot` | symbol (the service's name) | `service-slot?`: its contract, its default provider, its deadline (SERVICES.md) | resolve |
| `service` | symbol (the service's name) | `provider?`: a provider name and an implementation, checked against the slot's contract at `register!` | all |
| `wrap` | `(cons/c symbol? any/c)` (the wrapped entry's kind and key) | owned `(-> procedure? procedure?)` | all |
| `owner` | symbol (the owner's id) | `owner?` | resolve |
| `undo-action` | symbol | owned `(-> void?)`: run on the owner's unload | all |

### 6.5 Wraps

A wrap is an entry of kind `wrap` whose key names the wrapped entry's kind and key. When a procedure-valued entry
is resolved, the kernel applies its wraps, oldest innermost, each as its owner:

```racket
(register! 'wrap (cons 'command 'save)
           (lambda (next) (lambda (ctx . args) (log-save ctx) (apply next ctx args))))
```

| Binding | Contract | Tier |
|---|---|---|
| `entry-wraps` | `(-> entry? (listof entry?))` | E: for Explain |

So advice is always visible ("Save is wrapped by Backups, ext/backups.rkt line 9"), and unloading the wrapper's owner
removes exactly that wrap.

## 7. Command (`command.rkt`)

### 7.1 Declaring

```racket
(define-command (go-to-line [n line-number #:prompt "Line"])
  #:title "Go to Line"
  #:help "Moves the caret to the start of a line."
  #:applies (lambda (ctx) (context-view ctx))
  (put-caret! ctx (line-start ctx n)))   ; the window's business (§3.5)
```

- The form registers an entry of kind `command` keyed by the name, owned by the module's owner, with the site of the
  form.
- In the body, `ctx` is bound to the context (§7.4); the arguments are bound by name.
- Every argument is `[id type option ...]`, where `type` is an expression giving a `presentation-type?`. An
  argument without a type is a syntax error (`syntax-parse`, naming the argument).
- `#:title` and `#:help` are required. `#:repeatable? #f` keeps the command out of `last-run`; `#:scope` registers it
  in a scope.
- The body returns an invocation to run next, a list of them, or `(void)` for none. It changes documents by asking the service `documents` (§4.2), and sees
  each change at once; all of them belong to the run.
- `define-command` also binds `name` to a plain procedure `(name ctx arg ...)` which
  runs no hooks and records no run: the form for tests and for one command calling another
  (§7.8).

| Binding | Contract | Tier |
|---|---|---|
| `define-command` | syntax | E |
| `command?` and accessors (`command-name`, `-title`, `-help`, `-arguments`, `-applies`, `-procedure`) | `struct-out` | E |
| `argument?` and accessors (`argument-name`, `-type`, `-prompt`, `-default`, `-optional?`) | `struct-out` | E |
| `make-command`, `make-argument` | what the form expands to, for a command made from data | E |
| `command-asks-for` | `(-> command? string?)` | E: "a line number, a heading" |
| `access-to-run` | `(-> registry? (listof symbol?) owner? (or/c 'anyone request?))` | S: what a kind of entry that names commands takes, for `#:access` (§9.1): a binding, a menu item |
| `commands-for` | `(-> context? (listof presented?) (listof command?))` | E: what a context menu lists (PRESENTATIONS.md §8.3) |

### 7.2 Arguments by presentation type

An argument's type is a presentation type (PRESENTATIONS.md), not an asking style. "A line number", "a file",
"a heading", "a task" are each a type; the type supplies the noun, how to read typed text, and the candidates on
screen. So the same declaration drives the palette's prompt, a form, a menu's submenu, the value under the pointer,
a scripted call and a recording.

Options:

| Option | Meaning |
|---|---|
| `#:prompt string` | the field's label; default the type's noun, capitalised |
| `#:default (ctx -> value)` | a proposed answer, computed when asking |
| `#:optional` | the argument may be absent; the body sees `#f` |
| `#:many` | the argument is a non-empty list of values of the type: "Move the selected files" |
| `#:from-subject` | taken from the context's subject (the value under the pointer, or the selection) when one fits the type, and never asked; asked otherwise |

`#:from-subject` generalises ARGS's `the-selection`: a command over "the heading under the caret" or "the selected
rows" declares it once, and acting on a visible value of the right type fills it (ARCHITECTURE.md §2.3).

### 7.3 Filling arguments happens before the body, outside the loop

A run's arguments are complete before its body starts. The body never asks a person anything.

1. Given values fill the arguments in order. A given value is checked with `presentation-type-accepts?`; a wrong one
   raises naming the command, the argument and the type. More values than arguments raises.
2. `#:from-subject` arguments are taken from the subject when it holds a value the type accepts.
3. The rest are asked: from the answers of `call-with-answers` inside one (tests), else by the **asker** service (§7.6).

   A caller that knows some later argument and not an earlier one gives `'#:subject` (take it from the subject) or
   `'#:none` (leave the optional one absent) in the earlier one's place; recorded steps use both.
4. The asker answers asynchronously. While it asks, the loop goes on running other invocations (typing in another
   view, a click), and `run-command` gives `'asking` and does not wait, since the window's thread may be what waits
   and the asker needs it. When the answers come, the invocation is queued with them, and the context captured at step 0 is
   used (§7.4). Nobody waits for the command by then, so the asker may give `#:ended` with the answers: a procedure that is
   told how it ended, `'done` or the like, or `(cons 'raise exception)`. Rackmac's own shows the person why it failed.
5. **Cancel** (Escape, or an answer of `#f`) means nothing runs: no hook, no recording step, no recent entry, and no
   change. Cancel is the value `cancelled`, never an `exn`.

A command that needs a person's answer halfway (Quit asking about each unsaved document) returns, as its result, a
follow-up invocation (§7.7) instead of asking. The kernel queues it after the run has ended. So the loop never waits on
a person, and "typing never waits" holds for commands as it does for workers. The owner decided this on 2026-12-21
(DECISIONS.md, entry 14).

| Binding | Contract | Tier |
|---|---|---|
| `cancelled`, `cancelled?` | the cancel value and its predicate | E |
| `call-with-answers` | `(-> list? (-> any) any)` | E: fails when answers are left over |

Answers are values, not typed text (`12`, not `"12"`), each checked against its type; running out raises "no answer
left for Line". A test never opens anything.

### 7.4 Context is a value

```racket
(struct context
  (workspace     ; workspace?: the snapshot when the invocation was made
   view          ; (or/c #f view-id?): the view it was made in
   document      ; (or/c #f document-number?): that view's document
   subject       ; subject? (PRESENTATIONS.md): what is under the pointer and selected
   scope         ; scope-chain? (§8.2): resolved once, for this invocation
   source        ; (or/c 'key 'menu 'palette 'toolbar 'context-menu 'script 'replay 'follow-up)
   extend?       ; boolean?: made with Shift held, so a motion extends the selection
   caller        ; symbol?: 'person, 'kernel or the id of the part that asked
   run           ; (or/c #f exact-nonnegative-integer?): the run's id, once there is one
   addresses)    ; argument name -> the address its value was taken from; read by context-argument-address
  #:sealed)      ; and opaque (§2 rule 2)
```

| Binding | Contract | Tier |
|---|---|---|
| `context?` and accessors | `struct-out` | E |
| `context-value` | `(-> context? (or/c #f any/c))` | E: the document's value, or `#f` |
| `context-record` | `(-> context? (or/c #f document-record?))` | E: the document's record, for its version |
| `context-selection` | `(-> context? (or/c #f (list/c from to)))` | Parts only: what is chosen in the text the command was run in |
| `context-derived` | `(-> context? symbol? any/c)` | Parts only: what was last worked out from the document under that name (`derived`), or `#f` |
| `context-focus` | `(-> context? any/c)` | Parts only: the value of what the person was at, such as a panel's row, or `#f` |
| `context-setting` | `(-> context? symbol? any/c)` | E: §8.4, in this context's scope |
| `context-argument-address` | `(-> context? symbol? (or/c #f address? (listof (or/c #f address?))))` | E: where the argument's value lives, to change it there |
| `context-refresh` | `(-> context? context?)` | S: the same place in the current workspace |

- **`source` and `caller` cannot be claimed.** A context made by a part gets `'script` and the part's id,
  whatever it asked for, since what a person did is told from what a part did by them.

- **The context is captured when the invocation is made**, before asking, from the view the person acted in. A
  command the palette asks for gets the view from before the palette opened. There is no global "current document"
  and no reader of one: a body reads `ctx`.
- **A click or key during an ask is its own invocation**, with its own context, run, hooks and recording step. It is
  not nested in the command being asked for.
- **A document closed while a command was being asked for**: when the answers arrive, the kernel checks that the
  context's document is still open; if not, the run is cancelled and the reporter says why ("Go to Line: the
  document was closed"). If it is open but has moved on, the body runs on the fresh workspace (the context's
  `workspace` is refreshed to the current one; `view` and `document` are kept).
- **A part's command sees the one document of its context** unless it was given `(documents read)` (§9.2), whoever made the context.
  `context-refresh` gives the whole workspace, so a part does not have it.

### 7.5 Applies

`#:applies` is a pure predicate on the context. Menus, the palette and the toolbar ask it to dim or order commands.
It sees no arguments (it is asked before any). `run-command` checks it too: a command that does not apply in its
context is not run, and the reporter says "Go to Line does not apply here". A region's key whose command does not
apply does nothing; the key does not pass to a lower layer (§12.3).

A `command-limit` says that a command can do nothing in a scope, and why: `(register! 'command-limit 'insert-contents (make-command-limit "An .rtf file cannot store this." #:note "not in .rtf")
#:scope (in-kind 'rtf))`. It is for what a file format has no place for. So a format says itself what it cannot store, and the command does not have to know the formats. The command does not apply
there, menus and the toolbar dim it, and running it all the same fails with the reason, which the window shows. With `#:when` it depends on the context too. `(limits-at ctx)` gives a procedure from
a command's name to its limit there, or `#f`.

### 7.6 The three services the kernel calls

| Service | Contract (sketch) | Called |
|---|---|---|
| `asker` | `(-> command? (listof argument?) context? (->* ((or/c cancelled? list?)) (#:ended (or/c #f (-> any/c any))) any) any)` | to fill missing arguments; answers by calling the given procedure, from any thread |
| `reporter` | `(-> report? void?)` | for errors, refusals, slow work, failed loads, Stop |
| `clock` | `(-> real?)` (milliseconds) | for budgets and grouping; replaced in tests |

They are services like any other (§7.6.1). With no asker registered (a headless test), asking raises "Go to Line asks
for a line number, and nothing here can ask: use call-with-answers". The kernel never opens a window. The rest of
the catalogue is `SERVICES.md`'s.

```racket
(struct report (level owner subject message detail) #:transparent)   ; level info with the detail logged-info, logged-warning or logged-error: a line that the part wrote itself, which recent-reports leaves out
;; level: 'error 'refused 'slow 'stopped 'load-failed 'info; subject: a command, kind or entry name
```

#### 7.6.1 Service slots and providers

A slot (kind `service-slot`) declares a service's contract, its default provider and a deadline per operation.
Several providers may register under one service name (kind `service`, one entry per provider name), each checked
against the slot's contract at `register!`.

| Binding | Contract | Tier |
|---|---|---|
| `service-ref` | `(-> symbol? scope-chain? any/c)` | E: the provider the setting `services.<name>` names, resolved in the chain (§8.4); else the one of a shipped part or of the window's program; else the slot's default. The shipped part is loaded again when nothing is left |
| `service-slot?`, `provider?`, `operation?` and accessors | `struct-out` | E |
| `make-service-slot` | name, contract, default; `#:deadline #:scopes #:operations #:cell-form #:cell-value #:provider-needs #:doc` | S: the kernel's |
| `set-provider-aside!` | `(-> symbol? scope-chain? string? void?)` | S: for the program, when what a provider gave cannot be used, as a view that could not be made: the next one answers until the next start |
| `appoint-provider!`, `accept-provider!`, `restore-provider!`, `appointed-provider`, `provider-on-trial?`, `ship-provider!` | | S: for a service with a cell |

- The provider's operations are owned procedures (§9.2). When one raises, breaks the slot's contract or misses its
  deadline, the invoker records a **strike** against the provider and answers that call from the next one: Rackmac's own, then the
  default. After three strikes in a minute the next one answers for the rest of the session, and the reporter says so. Where nothing is
  next, the failure goes to the caller and there is no strike.
- A call is late by the time that it took itself, not by that of the collector, other threads or other programs; and one that waited, when it was away ten times as long. So a provider that only waits, as for a file or a lock, is reported later than one that computes: after 200 ms when its deadline is 20.
- **A slot may have no default**: `picker` has none, since only a part draws it. So a picker that is turned off does not stay off:
  the shipped one is brought back at the next call, or at once when it was the shipped one that the kernel turned off.
- **A slot may say what its provider must hold** (`#:provider-needs`), when it hands the provider more than its own request says: `editor` hands it a document's text
  and has it changed, so its provider needs `(documents read)` and `(documents change)`.
- A provider is chosen per invocation, when the context is made: a swap takes effect between commands, never inside
  one.
- **An operation says what calling it takes** (`operation`): a request, `'anyone`, or nothing for `(call (service <name>))`; and whether a call of it is
  kept during a trial, which one that only reads is not.
- **A refusal is an answer**, such as that there is no such document. It goes to the caller and is no strike.
- **A service with a cell** ([REDESIGN.md](REDESIGN.md) §3.12) keeps its value in the kernel. The part gets the grant for the cell from
  `provide-service!`, and it opens the cell from when the kernel appoints that provider until it appoints another. There is one provider and no default:
  a failure goes to the caller. Appointing needs the part's `provide` grant, so the approval of its content.
- **A handle** (`make-document-handle`) stands for one thing of a service's, such as one document, and names the operations it is good for. Whoever is handed it may
  call those with it as the first argument, without the grant for the service, and learns nothing else from it. Only the provider can look inside.

#### 7.6.2 The write primitive (`files.rkt`)

Writing a file is the one piece of I/O the kernel owns, because recovery and save depend on it being right.

| Binding | Contract | Tier |
|---|---|---|
| `write-whole-file!` | `(-> path-string? bytes? void?)` | S: raises when it could not, and then the file is as it was |
| `may-be-granted?` | `(-> path? boolean?)` | S: whether a part may be handed the file at all (§9.5, "never given") |
| `real-place` | `(-> path? path?)` | S: a complete path with no link in it. It need not exist; raises for a link to what is not there |
| `below?` | `(-> path? path? boolean?)` | S: whether the first is the second, or in it, wherever links lead |

It writes a temporary file beside the target, flushes it to the disk, and renames it over the target, then flushes the folder (2026-12-24, compiled and timed,
not tested). `file-write!` (§9.5) is the same with a grant. The flush is a foreign call, which the kernel does not make: it is the host door `flush-to-disk`,
which `rackmac-shell/host.rkt` adds. **Without that door nothing is flushed.** On Windows the new file replaces the old one in one step too. While another program has the file open that is tried for 2 seconds; then the old file is put aside first, where that program allows it, and otherwise it stays and Save says so (#865).

### 7.7 Invocations

An invocation is the data that asks the loop to run a command. Keys, menus, the palette, scripts and recordings all
make one.

```racket
(struct invocation
  (command       ; symbol?
   arguments     ; list?: given values, possibly fewer than declared
   context       ; context?
   key)          ; (or/c #f key-chord?): set when a key's region binding started it (§12.3)
  #:transparent)

(struct invocation-template (command arguments) #:transparent)  ; what a key or menu item holds
```

| Binding | Contract | Tier |
|---|---|---|
| `make-invocation` | `(->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) invocation?)` | E: a follow-up (§7.3) |
| `invoke` | `(->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) void?)` | E: queues it; returns at once |
| `run-command` | `(->* (symbol? context?) (#:arguments list?) (or/c 'done cancelled? 'not-applicable 'stopped 'asking))` | S: runs it on the loop and waits until its last follow-up has ended, or gives `'asking` when the person is asked for an argument; raises what the command raised; for scripts and tests |
| `run-command-evt` | `(->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) evt?)` | S: starts it, and the event is ready once, with what `run-command` gives or raises; for a thread that hears other things meanwhile |
| `make-context` | `(->* (workspace?) (#:view (or/c #f view-id?) #:subject subject? #:source symbol?) context?)` | S: the shell makes contexts; tests too |

### 7.8 One command calling another

A body calls another command's plain procedure, with all its arguments given:
`(save ctx)`. That runs the other body inside this run: no second run, no hooks, no
recording step, one undo step per root. Wraps on the called command apply, because the plain procedure resolves the
entry with its wraps at call time. A body may not cause asking; a missing argument in a nested call raises.

### 7.9 Recording steps

A run is recorded (by `rackmac-shell/recording.rkt`, from the hook `after-command`, §10.1) as a readable S-expression. What the keys type, move and
delete in a text is no run of a command that would mean the same elsewhere, so it is recorded as the commands of `rackmac-shell/at-caret.rkt` that do it where the caret is:

| Step | When |
|---|---|
| `name` | a command with no given or asked arguments |
| `(run name v ...)` | a command with asked or given values, in order |
| `(key "Tab")` | a command a region's key binding started (§12.3): a replay resolves the key again at the caret |
| `(extend-selection step)` | the step with Shift held |

An argument in a `(run ...)` step is one of:

| Form | The argument is |
|---|---|
| a string, number, symbol or `#t` | itself |
| `(#:value v)` | `v`, where it could be read as one of these forms, or is `#f` |
| `#:subject` | read from the subject at replay |
| `(#:ref type datum)` | what the type's `#:dereference` makes of the datum |
| `(#:at type root key ...)` | what is at that address, found again (PRESENTATIONS.md §5.3) |
| `(#:document datum)` | an open document, by its path or its place in the order |
| `#:document` | a handle for the document of the context, at replay as at the first time |
| `(#:list a ...)` | a `#:many` argument's values |

Values in a step are those a recording can `write` and `read` back: strings, symbols, numbers, booleans other than
`#f`, and lists of these. A presentation type whose values are not such data supplies a reference form, `#:reference`
and `#:dereference` (PRESENTATIONS.md §4); a path is written as a string. `#:from-subject` values are re-read from the
subject at replay, never stored. Old saved steps (`name`, `(extend-selection name)`) still read.

| Binding | Contract | Tier |
|---|---|---|
| `invocation->step` | `(-> invocation? step-datum?)` | S |
| `step->invocation` | `(-> step-datum? context? invocation?)` | S |
| `step-datum?` | `(-> any/c boolean?)` | E |
| `call-invocation` | `(-> invocation? (listof invocation?))` | S: inside the run that is going on, with its arguments found as for one of its own; gives its follow-ups. So a recording that is played is one step of undo, and Stop takes all of it back |

## 8. Scope (`scope.rkt`)

### 8.1 Scopes

An entry's scope says where it applies.

```racket
(struct scope (level value) #:transparent)
;; level: 'region 'document 'mode 'kind 'folder 'everywhere
```

| Binding | Contract | Tier |
|---|---|---|
| `everywhere` | `scope?` | E: the default |
| `in-region` | `(-> symbol? scope?)` | E |
| `in-document` | `(-> document-number? scope?)` | E |
| `in-mode` | `(-> symbol? scope?)` | E |
| `in-kind` | `(-> symbol? scope?)` | E |
| `in-folder` | `(-> path? scope?)` | E |
| `scope?` and accessors | `struct-out` | E |

A scope may be combined with `in-kind`: `(in-region 'list-item #:kind 'markdown)` applies only in list items of
Markdown documents.

### 8.2 The scope chain

A context's scope chain is the list of scopes that hold at the place it was made, most specific first:

1. the regions holding the position (§8.6), innermost first; on a tie in length, a decoration's region before a
   provider's;
2. the document;
3. the active modes, most recently turned on first;
4. the document's kind, then its ancestors (`'(markdown text)`);
5. the document's folder, deepest first, up to the Library's root;
6. everywhere.

| Binding | Contract | Tier |
|---|---|---|
| `scope-chain?` | | E |
| `scope-chain` | `(-> workspace? registry? (or/c #f view-id?) scope-chain?)` | S: built once per invocation |
| `root-scope-chain` | `(-> workspace? registry? root? scope-chain?)` | S: a document's or the workspace's own chain, with no view |
| `scope-chain-levels` | `(-> scope-chain? (listof scope?))` | E |

### 8.3 Modes

A mode is a named bundle of entries with a scope: turning it on adds the mode to a view's or document's active
modes, and its entries, registered with `(in-mode 'name)`, start to match. A mode is an
entry of kind `mode`:

```racket
(struct mode-spec (name title doc applies-to) #:transparent)
;; applies-to: (listof symbol?) document kinds, or '() for any
```

Modes compose with no load-order effect, because resolution reads the chain, not the order modes were loaded in.

### 8.4 Resolving

One function resolves every `'resolve` kind: settings, keys, commands, services, region behaviour.

| Binding | Contract | Tier |
|---|---|---|
| `resolve` | `(-> symbol? any/c scope-chain? (or/c #f entry?))` | E |
| `resolve-all` | `(-> symbol? any/c scope-chain? (listof entry?))` | E: every matching entry in resolution order, for Explain ("shadowed by") |
| `resolve-every` | `(-> symbol? scope-chain? (listof entry?))` | E: the entry that wins for each key of a kind (every shortcut here) |
| `setting-ref` | `(-> symbol? scope-chain? any/c)` | E |
| `setting-change`, `setting-removal` | `(->* (symbol? any/c) (#:scope scope?) change?)`, `(->* (symbol?) (#:scope scope?) change?)` | E: changes of the settings document |
| `setting-spec?` and `make-setting-spec` | `(->* (symbol? flat-contract? any/c #:doc string?) (#:scopes (listof symbol?)) setting-spec?)` | E |

**The rule.** Among entries of the kind with the key, take the one whose scope is earliest in the chain. Among entries
at the same level, the person's beats trusted code's, which beats a service's, which beats a built-in's
(`owner-rank`, §9.1); then the newest registration wins. The owner chose this order on 2026-12-21 (narrower scope
first, then who; DECISIONS.md, entry 13). Explain shows every entry the winner shadowed (`resolve-all`).

**Settings.** `setting-ref` resolves among: the person's settings document (each entry in `settings.rkt` may carry a
scope, `#:in markdown`), `setting-value` entries registered by extensions (a mode setting its own line width), and the
spec's default, which is the last resort at `everywhere` with built-in rank. The value is checked against the spec's
contract; a person's bad value is reported once and the next candidate is used. A `setting-value` for a setting nobody
declared is refused, and so is one for `kernel.*` or `services.*` from anyone but the person or the kernel: they are
the limits an extension runs under and the services it talks to.

### 8.5 Keys

A key binding is an entry of kind `key-binding`, keyed by a `key-chord` (`(key-chord "Mod+S")`, spelled as `Mod`
for ⌘ or Ctrl). `resolve` gives the binding for one chord in a chain. Sequences and the Stop key are the shell's (`SERVICES.md`). What the person gave to a command is
in the setting `keys.own`, which the shell puts over the entries wherever that command resolves (`rackmac-shell/own-keys.rkt`).

| Binding | Contract | Tier |
|---|---|---|
| `key-chord` | `(-> string? key-chord?)` | E: raises on a chord it cannot read |
| `key-chord?`, `key-chord->string` | | E |

### 8.6 Regions

A region is a name for a range of text that has its own behaviour (keys, menu items, settings). Its ranges come from
either of two places:

- a **region provider**, asked at the position: `(provider value position)` gives `(cons from to)` or `#f`. It must
  read only the document's record, with what was derived from it (structure), as a structure provider must be a pure reader. Markdown's
  `list-item` provider is "the innermost block is a list item, or a paragraph or heading directly in one";
- a **decoration set** in the record's `derived` whose style names the region (`#:region 'citation`). Its ranges move with
  edits like any decoration.

A range holds the position when `from ≤ p ≤ to`, so Enter at the end of `- one` is in the item. The position is the
selection's start. The chain's regions are cached per (document value, position, kind, registry generation) with `eq?`
on the value, so up to three lookups in one key event compute once. A document kind with no providers pays one hash
lookup.

Clicks, hover and context-menu items on a region are presentation events: their order (innermost first until one
takes a click; every hover handler called, first cursor wins; every region's menu items, innermost first) is kept in
§12.3 and specified in `PRESENTATIONS.md`.

## 9. Parts and grants (`owner.rkt`)

The design is [REDESIGN.md](REDESIGN.md) §3.3 to §3.5; it replaced the layers of trust (DECISIONS.md, entry 22). This is what is built (2026-12-24).

### 9.1 Owners and grants

```racket
(struct owner
  (id            ; symbol?: 'kernel, 'person, or the part's id from its manifest
   from          ; (or/c 'kernel 'person 'installed 'shipped): orders entries at one scope, and gives no power
   source        ; (or/c #f path?)
   custodian     ; custodian?
   limits        ; limits?: memory (bytes) and time budgets (§10.2)
   grants        ; request -> grant
   enter         ; the one way into a part's code; #f for the kernel and the person, who are held to no list
   ended)        ; semaphore: posted when it is ended on purpose
  #:authentic)
```

A **request** is plain data, as a manifest writes it: `(documents read)`, `(provide picker)`, `(call (command save))`. A **grant** is the opaque value the
kernel makes of a request that the manifest asks for *and* the approval of that very content names. The code asks one question, `(holds? owner request)`.

| Binding | Contract | Tier |
|---|---|---|
| `owner?`, `owner-id`, `owner-from`, `owner-source`, `owner-requests` | | E |
| `current-owner` | `(-> owner?)` | E: read-only; there is no exported parameter to set it |
| `holds?` | `(-> owner? request? boolean?)` | E |
| `request?`, `grant?`, `grant-request`, `grant-live?` | | E: a grant's constructor is not exported |
| `make-grant` | `(->* (request?) (#:for (or/c #f owner?)) grant?)` | S: for what the person picked, such as a file in a dialog, to pass to a command. It ends with that owner |
| `revoke-grant!`, `take-back-grant!` | `(-> grant? void?)`, `(-> owner? request? boolean?)` | S: takes back one grant; the second the one that an owner was given |
| `owner-rank` | `(-> owner? exact-nonnegative-integer?)` | E: what the person set 3 > the person's parts 2 > installed ones 1 > shipped ones and the kernel 0 |
| `turned-off?`, `turn-on!` | `(-> symbol? ...)` | S: the third missed deadline, or the memory limit, turned the part off; it is not loaded again before it is turned on |

**What takes a grant.**

| To do this | A part needs |
|---|---|
| Register a name that someone else registered first, in any scope (#936) | `(replace (<kind> <name>))`. Without it a key is left out and the person told, and the part goes on (#996); anything else is refused |
| Go round another's entry, or hear another's hook (#937) | `(wrap (<kind> <name>))` |
| Run another's command, name it in a key binding, a row of keys, a key preset, a menu item or a toolbar button, or read another's setting (#937) | `(call (<kind> <name>))`, unless the command is declared `#:open?` |
| Give another's setting a value | `(replace (setting <name>))`; the kernel's and the choice of services never |
| Offer a service | `(provide <service>)`, from `(provides (service <name>))` in the manifest |
| Call a service | what the slot says for the operation; `(call (service <name>))` when it says nothing; or a handle (§7.6.1) |
| See documents other than its command's (#919); listen to commits; provide regions or derived values | `(documents read)` |
| Change such documents, or filter commits | `(documents change)` |

A registry kind says what it takes with `#:access`: `'anyone`, `'kernel`, a request, or a procedure of the registry and the entry that gives one of these. The kinds
`kind`, `owner` and `service-slot` are the kernel's alone. **Whoever has a name first has it.** When the kernel registers a name that a part had, the part's
entry goes and the part is told.

### 9.2 The one invoker

Every procedure in the registry is **owned** (`own`, `private/invoker.rkt`), and calling it enters its owner, whoever calls. There is one way in:
`call-as-owner`, which for a part goes on to `call-in-compartment` (§9.4).

1. **The caller is recorded by the kernel**, not told by the caller. A part reads its name with `current-caller` and asks `(caller-holds? request)`. It is true only
   on the thread of the call: a thread that `start-work` made is in nobody's call.
2. **What crosses is made safe to share** (`crossing`). From a part, as an argument or a result: a procedure becomes the part's own, owned; a string, a byte string or a vector that can
   change is copied; a box or a hash that can change is refused, because a thread ended while it uses such a hash can lock it for good. A transparent struct is
   taken apart and made again, which runs its guard, so this is done while the part's own code is what runs.
3. **What goes in is cut down to what the part may see** (`narrow`, `private/narrow.rkt`). Without `(documents read)` a context, an invocation, a run or a workspace holds the one document of the
   run and its views, and nothing of the others or their messages.
4. **The caller's clock rests** while another owner's code runs. So nobody pays for another's slowness, and no deadline ends another's work half-way.
   Collections of memory are no part's work: one of 400 ms was measured in a program with 200 MB in use, and a listener has 100. Of the time that passes, by which a call that waits is ended, they are left out up to half.
   So is the time in which other threads or programs had the processor: only what the call's own thread worked counts, so a busy computer ends no call.
   A call that waits, as for a lock, works no time, and is ended when it has taken ten times as long as it may work, but no longer than 10 s, or its own limit when that is more:
   a listener that waits for ever is ended after 1 s. The time that the computer sleeps does not count (`private/awake.rkt`), nor does it for a service's deadline or `program-run`.
5. **The kernel's code, called from a part,** runs outside the part's guard and custodian on a thread of the kernel's. Ending the part does not kill it
   half-way; Stop does end it.
6. A chain of parts calling each other may be 50 deep.
7. **What the kernel holds of a part's, it holds in a box of the part's custodian** (`keep-for`, `private/ambient.rkt`): its procedures in the registry and in views, its
   namespace, and what its threads were given. Racket charges what two custodians reach to the one above, except through such a box. Without it, all that a part keeps in
   its variables was charged to the kernel, and to no limit: one that only collected grew to 2 GB (#947). A thread of the kernel's waits for each part's
   custodian, so that a part that reaches its limit while nobody calls it is reported and turned off as well.
   **Rackmac's own parts are an exception:** one that is compiled already runs in the program's namespace, under names that only its own space knows (`shared-space`,
   `private/part.rkt`), since filling a namespace for each took a third of the start and 50 MB (OPTIMIZATION.md). What its modules' variables hold is the kernel's then, and the
   limit counts only what its calls and threads make. Its guard, grants, deadlines and Stop are as for any part. A part of the person's, a copy, and a shipped part that is
   loaded again have a namespace of their own.

### 9.3 Ending

`unload-owner!` (and `end-part!`): the undo actions run, newest first; the entries go in one step, with others' entries of kinds the owner defined, whose owners are
told; then its tasks end, and the custodian ends its threads and ports. All after the undo actions is done by a thread of the kernel's, so an owner is not left half
unloaded when whoever asked is ended meanwhile. A second call does nothing. A part may end only itself. After loading a part and ending it,
`(equal? (current-registry) before)` holds.

**No parallel thread is ever under an owner's custodian** (#935). On Racket 9.3, shutting a custodian down under a running parallel thread can stop the whole
program for good (rally #396), and a memory limit does that by itself. So a part's code, its tasks and its derived values run on ordinary threads, and the
parallel threads of the kernel's and the shell's tasks belong to the kernel's custodian, which is never shut down; those are killed one by one.

**Modules two threads share are loaded by one of them, before the other needs them** (#923). Racket does not guard a module's instantiation: a second
thread sees it half made, and a thread killed meanwhile leaves it so for good. A program requires `rackmac-kernel` before it starts threads of its own.

### 9.4 Parts and compartments

The design is [REDESIGN.md](REDESIGN.md) §3.3 and §3.5. `rackmac-shell/start.rkt` loads the shipped parts, Markdown among them. A feature’s kind, look, and commands live in the part that owns them, and a copy of that part carries that code. The PDF part is in the tree and is not in that list.

| Binding | Contract | Tier |
|---|---|---|
| `load-part!` | `(->* (path-string?) (#:from (or/c 'person 'installed 'shipped) #:approval (or/c #f approval?) #:limits limits? #:kept-in (or/c #f path-string?)) part?)` | S: no part may call it. An approval of other content is refused, and so is a part that is turned off |
| `read-part-manifest` | `(-> path-string? (values part-manifest? string?))` | S: what it asks for and its hash, for the prompt; runs nothing |
| `make-approval` | `(-> string? symbol? (listof request?) approval?)` | S |
| `part-started` | `(-> part? any/c)` | S: what the part's `start` returned |
| `call-part` | `(->* (part? procedure?) (#:deadline-ms (or/c #f (and/c real? positive?))) #:rest list? any)` | S: calls a procedure of the part's with another deadline than usual |
| `part-declaration`, `part-hash`, `part-owner`, `part-ended?` | from `part?` | S: the hash is of the manifest and all modules, SHA-256 in lower-case hex, for the approvals |
| `error-line` | `(-> any/c (or/c #f (cons/c string? exact-positive-integer?)))` | The part's file and the line where what was raised went wrong, or `#f` (`owner.rkt`) |
| `try-in-part` | `(-> owner? string? output-port? (or/c #f (cons/c string? (or/c #f pair?))))` | S: what a person types to try it inside a part, §9.8 |
| `end-part!` | `(-> part? void?)` | S |
| `call-in-compartment`, `call-on-account` | `private/compartment.rkt` | K: as the part, behind its guard; and the kernel's own work on the part's account |

- **`private/part.rkt`** reads a part as data, compiles it and keeps it. A part is a folder with `part.rktd`, or one module, which needs no
  manifest. Its modules are the `.rkt` files in the folder itself, and one requires another by its file name.
- **`private/compartment.rkt`** is what it runs in. A failure, a missed deadline and the memory limit are reported and counted: the third missed deadline, or the memory limit, turns the part off.
- **Reading and compiling have the deadline and the memory limit too**, though not the guard. A part has no phase-1 code, but a `define-syntax-rule`
  that expands to itself never ends, and neither does reading a number of a hundred million digits. Compiling may take the limit for loading, and that once more for each 100 kB of source.
- **A kept form** is trusted like the kernel's own code. It is good only for the same source, the same build of the language, the same Racket. It names no
  place on disk, except that of a part whose lines are marked. Whoever loads parts gives a folder that no part can write; it is made when the first form is kept.
  A shipped part is looked for first in the folder `compiled` beside the shipped parts, where the package that people install has them (`compile-shipped!`, #1074).
- **The guard** answers one question: whether something exists in the folders of Racket's own libraries, or what the current folder is, which Racket asks when a part's
  modules start.
- **Threads.** `start-work` stands for `thread`. A part may have four at a time. All parts' threads, and the tasks that call a part's code, together take one thread's turns from the loop (nested thread
  groups), and each may use a quarter of the processor's time, after which it is suspended for a while. So a door that a part may
  call from such a thread must not hold a lock while it runs.
- **`start` is given an immutable hash** from each request it was given to its grant. What it returns has crossed (§9.2), so a procedure among it runs as the part whoever calls it.
- **What a part can name of the kernel** is `private/part-doors.rkt`: registering, services, handles, commands and contexts, kinds of document, its grants and cells. Each
  runs on the part's own thread, which can be ended or suspended anywhere, so each changes shared state by one compare-and-set and holds no lock.
- **A kind of document of a part's** (#918, `private/part-kind.rkt`): the part gives functions over its own plain data. The kernel's `kind-value` and `kind-change` stand round
  that data, name the kind and hold no code. So each function runs as the part, under a command's time, and a part that is loaded again goes on with the values of before.

`bench/parts.rkt` measures it, by hand. Racket 9.3 on this Mac, 2026-12-24, before grants and with them:

| | Before, ms | With grants, ms |
|---|---|---|
| Thirty parts of 200 lines from kept forms, files read and hashed, **in a new process, as at a start** | 65 to 67 | **56 to 57**, 21 or 22 of them one collection of memory |
| The same in a process that has loaded them before | 29 to 30 | 33 to 34 |
| The same from source, compiled and kept | 2,200 | 2,500 |
| A call into a part, median and 99% | 0.005 and 0.014 | 0.007 and 0.021 |
| The same beside one thread that never rests | 0.005 and 0.081 | 0.007 and 0.092 |
| The same beside 17 such threads of five parts | 0.079 and 0.098 | 0.081 and 0.093 |
| A deadline of 100 ms on an endless call, alone and beside those 17 threads | ended after 100.1 and 100.2 | ended after 100.1; since only its own work counts (§9.2), 137 to 140 alone on a busy Mac, and 260 to 282 beside them |

With a minor collection of 0.8 ms first, thirty parts took 33 to 35 ms in a new process before grants; this was not measured again.

The collection is owed from loading the kernel: plain allocation in its place sets off the same one. Whoever loads the shipped parts at the start should ask for a
minor collection first. It is not known whether the large one is then avoided or only comes later.

### 9.5 Doors to what is outside

`private/doors.rkt`, for a part. Each takes the grant first, and whoever has the value may use it: a command that writes a file declares an argument of the type
`file-to-write-type` and is handed the file. There is no door that takes a path.

| Door | Grant | |
|---|---|---|
| `(file-read g)`, `(file-facts g)` | `(file <path> read)` or `read-write` | Bytes; size and time of change, or `#f` when there is no file. A file larger than half the part's memory is refused |
| `(file-write! g bytes)` | `(file <path> read-write)` | Beside it, flushed and renamed (§7.6.2); keeps the permissions |
| `(file-trash! g)`, `(file-delete! g)` | `(file <path> read-write)` | Moves the file to the system's trash; deletes it for good. Of a link, the link |
| `(folder-rename! g from to)` | `(folder <path> read-write)` | Both are names in the folder. A name that is taken is refused |
| `(folder-list g)`, `(folder-make! g)` | `(folder <path> ...)` | Names, each `'file` or `'folder`; makes the folder |
| `(folder-file g name [mode])`, `(folder-subfolder g name [mode])` | `(folder <path> ...)` | A narrower grant, for one file or folder in it |
| `(network-connect g #:tls? #t)` | `(network <host> <port>)` | Two ports. The host has to prove its name, unless `#:tls? #f`. At most 30 s |
| `(program-run g arguments #:input #:in #:within-ms)` | `(program <path>)` | Exit code, output, errors. No shell. Ended after 60 s unless told otherwise |
| `(program-start g arguments #:in #:memory-mb)` | `(program <path>)` | A program that goes on after the call. No shell. A part has eight at a time |
| `(program-next-evt p)` | | An event: `(output <bytes>)` or `(errors <bytes>)` as the program writes, and in the end `(ended <code>)`; `memory` for the code when it took more than it may, `#f` when it was ended from here |
| `(program-write! p bytes)`, `(program-close-input! p)`, `(program-stop! p)` | | Input to it, the end of the input, and the end of the program with what it started |
| `(environment-read g)` | `(environment <name>)` | A string or `#f` |
| `(clipboard-text g)` | `(clipboard-read)` | A string or `#f`. At most 5 s |
| `(open-with-system g what)` | `(open-with-system)` | An http, https or mailto link, or a file's grant |

- **A path** in a request is complete, or starts with `~/`. Links are followed, and files are compared by their identity on the disk and not by name, so neither a link nor
  another spelling leads out of a folder (`private/places.rkt`). Between the check and the opening another program could still change a link; that is accepted (TRUST.md §9.5).
- **Never given**, whatever was approved: the folder of the kernel's file, the shipped parts, the kept forms, the kernel, Racket's libraries, and what the program adds with `#:never`: its settings and data, and the whole of an installed application, whose compiled files run as Rackmac's own code.
- **A program by its name.** Git and Python are elsewhere on each computer, so a manifest can ask for `(program "git")`. The person points to the program, and what is approved is
  `(program "git" "/opt/homebrew/bin/git")`; the grant still goes by the request as the part wrote it. Without a path nothing is given. A part cannot write the path itself, and an update of the part offers the one from before.
- **A program that keeps running** (`program-start`) belongs to its grant. It ends with the grant, with the part, with the run that started it when that is stopped, and with `(stop-programs!)`, which
  the shell calls for Stop: ⌘. and the menu, but not Escape. `(running-programs)` says whose they are. They are entries of the kind `running-program`, which no part can add or read. `program-run` is ended in the same ways.
- **What such a program writes is not kept by the kernel.** One piece of at most 64 KB is read, and the next when the part has taken it, so the system has a program wait that writes faster than its part reads.
  Its memory is limited only when `#:memory-mb` says so, through the host door `limited-program` (Rally's `launch-worker`). On Windows every program goes through that door, since only so what it started ends with it. On Linux without systemd the system limits addresses and not memory, which some programs do not bear.
- **`network-connect`, `program-run`, `program-write!` and `clipboard-text` are refused inside a call.** A part uses them in `start-work`, and has the loop run a command with the result (`ask-for-command`).
- **The work is the kernel's**, outside the part's guard. Each grant has a custodian below the part's, and what a door opens is under it. So it is closed when the grant is taken back or the part ends.
- **The two ports of `network-connect` are the one thing that is handed to a part and can change.** The rule that only unchangeable data crosses (§9.2) does not hold for them.
- **The kernel has no window.** The clipboard and opening go through entries of the kind `host-door`, which only the kernel's side can add: `clipboard-text`, `open-url`, `open-file`, `trash`, `limited-program`, `flush-to-disk`.
  `rackmac-shell/host.rkt` adds them from Rally's public names. Without them the door is refused, except that a file is then written without the flush.
- **A command's argument** that is a file or a folder has one of the types `file-to-read-type`, `file-to-write-type`, `folder-to-read-type` and `folder-to-write-type`. Whoever fills it in makes the grant
  with `make-grant`. A grant has no written form, so a command that was given one cannot be recorded yet.

### 9.6 Approvals, the start and safe mode

| Binding | Contract | |
|---|---|---|
| `set-kernel-home!` | `#:file #:shipped #:kept-in #:never #:safe?` | S: once, before any part is loaded: the kernel's file, the folder of the shipped parts, that of the kept forms, what is never given, and safe mode |
| `load-parts!` | `(->* ((listof path-string?)) (#:person ... #:installed ...) (values (listof part?) (listof question?)))` | S: the shipped parts in the order given, then the others that are approved. Gives a question for each that is not |
| `part-question` | `(-> path-string? (or/c #f question?))` | S: `#f` when this content is approved, or it is the person's own and nothing of it is asked at loading |
| `question-part`, `-path`, `-hash`, `-requests`, `-before`, `-whose` | | S: `whose` is `'own`, `'changed` or `'other` (TRUST.md §17). `before` has the requests that were approved for other content of that part, so a prompt can show what is new |
| `request-words` | `(-> request? string?)` | S: what saying yes allows, in plain words |
| `answer-question!` | `(->* (question? (listof ...)) (#:mine? boolean?) approval?)` | S: writes the approval, in place of earlier ones of that part, or with `#:mine?` that the part is the person's own. Only what the part asks for can be approved. A program that it asks for by name without its path is asked about when it is used |
| `request-by-name?` | `(-> request? boolean?)` | It asks for a program that the person has to point to |
| `program-from-before` | `(-> symbol? request? (or/c #f string?))` | S: the one that the person chose before for this part |
| `load-part-again!` | `(-> path-string? #:from ... #:approval approval? part?)` | S: loads the part as its files are now, and then ends the copy that was loaded. When it does not load, that copy goes on |
| `turn-off-part!`, `turn-on-part!`, `part-off?` | `(-> symbol? ...)` | S: the person does not want it now. Its approval stays, and it is not loaded at a start. Turning off a copy of a shipped part has the shipped one back first, and gives the changes that no longer fit |
| `approvals-now`, `withdraw-approval!` | | S: for the list of parts |
| `keep-provider!`, `forget-provider!` | `(-> symbol? void?)` | S: the person accepts the provider that is on trial, and then it is written; or goes back to the shipped one at the next start |
| `patches-of` | `(-> path-string? (or/c #f (cons/c symbol? (listof (cons/c patch? (or/c #f part-definition?))))))` | S: of a folder with changed definitions, the shipped part and each change with what the shipped part says now. Also when it cannot be loaded |
| `module-definitions` | `(-> path-string? (listof part-definition?))` | The definitions in a part's module: name, place, text and hash. Only read |
| `approval-of` | `(-> path-string? (or/c #f approval?))` | S: with which the part can be loaded as its files are now |
| `claim-part!`, `disown-part!`, `part-standing`, `own-file-written!` | | S: whose a part is |
| `level-now`, `set-level!`, `permissions-of`, `forget-permissions!`, `asked-now?` | | S: how often to ask, and what was allowed for good |
| `ask-with!`, `near-with!`, `declare-reach!`, `permit-part!` (`window.rkt`) | | S: how the window asks, what is near, and what it does on a part's word |
| `safe-mode?` | `(-> boolean?)` | S |

- **A provider on trial is never written:** `keep-provider!` ends the trial first, and nothing else writes one.
- **A part that asks for nothing is asked about too**, since a file that another program put there must not run.
- **An approval is for the next load.** A loaded part is not given more.
- **Turned off is written** in the kernel's file, as `(off <id>)`, so it holds at the next start. A shipped part cannot be turned off, only replaced or copied.
- **A part's name is its own.** Who owns something goes by the part's id, so a part of the person's may not take a shipped part's, nor that of a part loaded from another folder.
- **A copy of a shipped part** has that part's id, and `(copy-of "<hash>")` in its manifest: the hash of the content it was copied from (#840). So the names, hooks and settings of the
  shipped part are its own. That it may take the place is one request more, `(replace (part <id>))`, which the person approves like any other; without it the copy is not loaded.
  The copy is loaded before the shipped part ends, and the other way round, so there is no moment without either, and when the copy does not load the shipped part goes on. Turning the copy off,
  withdrawing its approval, or the kernel's ending it brings the shipped part back; the kind `shipped-part` has how. A copy that was on trial and not kept is not used at the next start.
- **A shipped part with changed definitions** (#1060) is a folder whose manifest has the part's id and `(patches ("<file>" "<module>" <name> "<hash>") ...)`, and nothing else: each file has the
  person's version of one definition, with what it needs beside it, and the hash is of what Rackmac's own said then, so not of its comments. Read, it is a copy of the shipped part as that is now,
  with these in place of its own, and it takes that part's place as any copy does. An approval of it is for the person's files and for what the part asks for: an update of the rest of the shipped
  part needs no new one unless it asks for more. When the shipped definition is another by now, or gone, the part is not loaded, the shipped one goes on, and `patches-of` has both to show.
- **Loaded again, a part keeps its place:** a service whose value the kernel keeps goes from the old copy to the new one, on trial.
- **Shipped** is what lies in the folder that was said, whatever `#:from` says. Its manifest is its approval. It is also the part that is brought when nobody provides its service (`ship-provider!`).
- **In safe mode** the loader refuses every other part, and the start does not look at approvals or chosen providers. Withdrawing an approval and going back to a shipped provider still work, as they are ways out.
- One part that fails is reported (`'load-failed`) and stops no other.

### 9.7 A part and the window

The kernel has no window. The shell is the window. `window.rkt` is for the program that has one; [ELEMENTS.md](ELEMENTS.md) says what Rackmac does with it.

A part’s code runs as that part, with the grants it was given. The kernel does not run a part’s procedure. A part reads a document and draws its look through those grants. Window state the shell itself holds is not a reason to run Markdown, or any other feature, as the kernel. A library a part requires may parse bytes. It does not run the window, and it does not own a feature’s kind, look, or commands.

| Binding | Contract | |
|---|---|---|
| `offer-library!` | `(->* (symbol? path? namespace? #:identity string?) (#:needs (or/c #f known-request?)) void?)` | The program's own copy of a module, for parts to require by that name: the part's space knows it (`private/space.rkt`). The names a part can write are in `part/language.rkt` |
| `hand-over` | `(-> any/c (-> procedure? any/c) any/c)` | A value as the running part gives it to the window: every procedure in it runs in place as that part. The second argument tells procedures that stay as they are |
| `call-window` | `(->* ((-> any)) (#:within (-> (-> any) any)) any)` | For the running part: the window's own work, with the kernel's settings, on the same thread. `#:within` goes round it in place of what `run-outside-in!` was given |
| `rallys-values-in!` | `(-> (-> procedure? any/c) void?)` | Tells the procedures that are the toolkit's own values, such as an action, which parts give each other as they are |
| `run-outside-in!` | `(-> (-> (-> any) any) void?)` | What goes round the kernel's and the program's code whenever a part has called it. The window's toolkit may keep whose code runs too, and here it is told that it is not the part's |
| `names-for-parts` | `(-> (hash/c symbol? (listof symbol?)))` | The names that a part can write and that are not Racket's, by library (What Does This Do?, #619) |
| `every-name-for-parts` | the same | With Racket's own names, for what is offered while a part is written (#681) |
| `file-that-defines` | `(-> symbol? symbol? (or/c #f (cons/c path? symbol?)))` | The file that defines a name of a library that parts may require, or of one of Racket's, and its name there (Show Definition, #683). The library is loaded for this and not run |
| `call-view` | `(-> procedure? any)` | For the program: makes a part's view, with the time that loading has |

- **In place.** A window takes changes on its own thread alone. So such a procedure runs on the thread that calls it, with the part's guard, inspector, environment, grants and custodian
  put over the ones that hold there. What the caller keeps in parameters of its own goes on.
- **One that holds the window is ended.** The part's own code gets a break when it has held the window for 2 seconds, working or waiting, or for all the time that making a view has, and the call fails as one that raises. What it has the window do is never broken off.
  One that worked longer than a callback may, or took ten times as long, is reported when it returns. The third within a minute that was late or was ended turns the part off, and so does the third that fails. A foreign call that does not return cannot be ended, and Stop does not reach these calls, since the window reads its key.
  What such a call allocates is not charged to the part.
  The time counts the part's own code: not what it has the window or another owner do, and not all of a collection of memory.
- **All of it needs the grant `(view elements)`.** What a view starts is under that grant's custodian, and ends with it.
- **A library** goes only to a part whose source names it and which holds what the library needs. Its identity is in the key of the part's kept form.
- **A part with `(full)`** may be written in any `#lang` (`private/part.rkt`, "a part in ordinary Racket"). It has Racket's modules, Rackmac's own guard and environment, and
  the kernel's names for parts as `'rackmac/kernel`. Deadlines, the memory limit and the grants for doors hold as before. It runs from the source that was approved and is not kept compiled.

### 9.8 Errors and lines, and trying something inside a part

- **An error names its line.** A part that is not one of Rackmac's own is compiled so that it remembers which of its lines it is at (`private/line-marks.rkt`):
  a call has a continuation mark where its line is another than that of what is around it. `error-line` reads the newest one, or the place that Racket's reader and
  compiler give. It makes such a part slower, by a third to a half in programs that do nothing but call; Rackmac's own parts are compiled without it.
  The lines are marked while the module is expanded, under the weaker code inspector (`private/line-begin.rkt`), so what that refuses is refused, and each module is
  expanded once: that runs the macros' code of every library under it, which takes longer than most modules' own text.
- **`try-in-part`** runs expressions and definitions in the part's main module: with that module's names, the part language with its list of libraries, and the part's guard, inspector, grants and
  memory limit. Typing it is the approval ([TRUST.md](TRUST.md) §8). It has no deadline: ending the thread that called it ends it. A mistake is given back and is no failure of the part's,
  so the part is not turned off for it. No part may call it.
- What was defined there goes when the part is loaded again.
- **In which module, and from which file.** `#:module` says which module's names it has, and `#:source` and `#:line` where the text is from, for the place of a mistake.
- **A definition of a name that is there takes its place** for all that were given the function before (`private/live.rkt`). `live-changes` lists what was changed, with what the part had when it was loaded, and
  `take-back-change!` has that again. What an expression registered is listed too, and goes when it is taken back.
- **Going round a function.** A `wrap` under the key `(function . "part/file.rkt/name")` is asked about as `(wrap (function "part/file.rkt/name"))`. The oldest wrap is innermost, and one that fails as it is put round is left out.
  On the window's thread the function and its wraps run in place, each as its own part and with a callback's limits, when all of them were given `(view elements)`; what crosses between them is cut down and made fit as everywhere, and a
  procedure in it runs in place as the part whose it is. Elsewhere, or when one has no such grant, each runs on a nested thread.

## 10. Time (`time.rkt`)

### 10.1 The command loop

The kernel runs one loop thread. Every invocation is queued to it, and commands run on it one after another.

```racket
(struct run (id invocation owner started repeatable?) #:transparent)
```

The loop runs from the moment the package is instantiated.

For each invocation, in order of arrival:

1. Resolve the command in the context's scope chain at call time (late binding: a command replaced a moment ago is
   the new one). Unknown: report and drop.
2. Check `#:applies`.
3. Arguments are already filled (§7.3); if the invocation came complete, nothing is asked.
4. Fire the `before-command` hook, as the kernel.
5. Run the body (with its wraps) as the command's owner (§9.2), with `current-run` bound, under its budget.
6. Fire `after-command`, append the run to the log of runs (`private/run-log.rkt`), and queue the follow-up invocations that the body returned.

| Binding | Contract | Tier |
|---|---|---|
| `start-kernel!` | `(-> void?)` | S: everything is loaded: runs the hook `kernel-started`, once |
| `current-run-id` | `(-> (or/c #f exact-nonnegative-integer?))` | E |
| `run?` and accessors | | E |
| `recent-runs` | `(-> exact-nonnegative-integer? (listof run?))` | S: for recording and Repeat |
| `last-run` | `(-> (or/c #f run?))` | S: the palette itself is never last; the command chosen in it is |
| `follow-next!`, `stop-following!` | `(-> (-> symbol? any) (-> trace? any) void?)` | S: follows the next command that the first says yes to, and gives the second its `trace` |

**Following a command** (#686, `private/trace.rkt`). There is one place where an owner's code is entered (§9.2), so one place tells of every call from one owner into another:
whose code, what, how deep, how long, how long without the calls it made, and whether it failed. Meanwhile a thread of the kernel's looks each millisecond at what the innermost of
these calls is doing, which says in which functions the time went, also inside a part. So the times are a little longer than without. While nothing is followed, a call costs one look into a box.

The loop never waits on a person (§7.3) and never waits on a worker (§10.3). A command of the shell's that moves the caret waits for the interface thread, which answers
also while it waits for a command itself (`ask-window!` in `rackmac-shell/workspace.rkt`). Rally's interface thread sends invocations and
reads the workspace. Racket threads in one place are preemptive, so a worker thread cannot freeze the
loop, but it does share the CPU; heavy work goes to a place (§10.3).

### 10.2 Budgets and limits

| Budget | Default | On overrun |
|---|---|---|
| A command body (the shell's or the kernel's) | not timed | Stop ends it |
| A part's callback (hook, predicate, provider) | 100 ms of its own work, from its limits; 1 s when it waits (§9.2) | its thread is ended, and it is reported |
| What a part does as a service, such as an edit of a document, and what filters or hears a change of one | 2 s of its own work, from its limits; 10 s when it waits | as for a callback. It is a part of the command that asked, and grows with the document |
| A part's command body | 50 ms soft, 2 s of its own work hard, 10 s when it waits | soft: reported as slow, and the run finishes; hard: ended as by Stop |
| A listener, filter, hook entry, applies predicate, region provider | 2 ms soft | reported; after three overruns in a minute the reporter offers to turn the owner off (#614) |
| A part's memory: what it keeps, and what a call or a thread of its own uses, looked at after each large collection | 256 MiB, from its limits | custodian limit: the part is ended, turned off and reported |

The budgets are settings (`kernel.budget.*`), read through `setting-ref` at `everywhere`, so a person may change them
and an extension may not (settings at `everywhere` with person rank win). These limits hold a
part. How long a keystroke takes has none: it is measured by hand (`rackmac-shell/bench/key.rkt` for the whole app, `rackmac-parts/bench/key.rkt` for the parts)
and compared with the results before ([REDESIGN.md](REDESIGN.md) §3.6; DECISIONS.md, entry 24).

### 10.3 Stop

Stop is a person's act to get control back. It always works.

| Binding | Contract | Tier |
|---|---|---|
| `stop!` | `(-> void?)` | S: the host's input path calls it before the key service sees the key, never through the queue |
| `stopped`, `stopped?` | the value a stopped run returns | E |
| `running-programs` | `(-> (listof (cons/c symbol? path?)))` | S: the programs that parts have running, each with the part's id, the newest first (§9.5) |
| `stop-programs!` | `(-> void?)` | S: ends them all. They may have been started by a command that ended long ago, which `stop!` does not reach |

- **What it stops:** the running command, every task that run started, and every thread a part started in it with `start-work`. Queued invocations
  are kept.
- **How:** the shell's and the kernel's own code runs on the loop thread, so Stop breaks the loop thread (`break-thread`); the loop's
  per-run handler catches the break. If the run has not ended after 250 ms (breaks disabled), the kernel kills the
  loop thread and starts a fresh one. That is safe because all state is in immutable values, the registry's
  and those of the cells: the old thread holds nothing that the new one needs. A part's code runs on a thread of its own, which
  is ended at once, since a part can catch a break. That is no failure of the part's: it gets no strike and stays loaded.
- **Nothing lands late.** Code that the killed thread had called may run on for a moment. Before anything is taken back, each service's cell gets a fence
  (`cell-fence!`), so that whoever read it before loses the swap.
- The 250 ms are measured on the clock that setting the computer's time does not move.
- **What the run changed in documents is taken back.** The loop asks `documents` to `take-back` the run, which commits the opposite of each of its changes, newest first. A run whose body
  raises is taken back the same way. If the provider fails at this too, it is ended, and the shipped one takes the cell over and is asked again. The document is as it was, and counts as unmodified if it was. So is its
  past: the history part keeps what it had before the run's first commit, and has it again once the document has the value of then, with what could be redone. The window does the same for the
  carets in that document that the person has not moved since. When something else changed the document during the run, Undo passes over the step instead, since nothing of it is left. **Not put back:**
  what the command did to tabs, panels and messages, which are the window's.
- The reporter says what was stopped, and its owner.

### 10.4 Tasks, and what is derived from a document

Work that is not typing runs as a task: it reads a snapshot and computes on another thread or place. A change it asks for lands only if it can still be
moved past what the person did meanwhile (§4.4).

| Binding | Contract | Tier |
|---|---|---|
| `spawn-task` | `(->* ((-> workspace? any)) (#:name symbol?) task?)` | E |
| `place-apply` | `(-> (or/c module-path? path?) symbol? place-message-allowed? any/c)` | E: runs a module's function in a place of the pool and waits; from a task. Refused to a part, which has no limits in a place |
| `task-cancel!`, `task-done-evt`, `task?` | | E |
| `schedule-after` | `(-> exact-nonnegative-integer? (-> any) task?)` | E: a timer owned by the caller |

- **A task of the kernel's or the shell's runs on a parallel thread** (Racket 9's `#:pool 'own`); a part's runs on an ordinary one (§9.3, #935). With ordinary threads, which take turns, a busy
  background computation put the keystroke's 99th percentile at 1.0 ms; on parallel ones it is 0.2 ms.
- **A task loads no module.** What it uses is required by the extension's modules, so that it is there before any task
  runs; a `lazy-require` or `dynamic-require` in a task is reported by name (§9.3, #923). The report sees a module being
  loaded, not one that was declared and is only instantiated then. Work in a place is free of this: a place has modules
  of its own.
- A task runs as its owner. A thread of the kernel's watches it, and ends it when it is cancelled, when Stop ends its run and when its owner is unloaded.
- **What is computed from a document** (its look, its outline, a word count) is computed by the part that owns the feature. The part does that work and runs it as that part, through the grants it was given. The result is kept in the record's `derived`, where it moves with each change until the next arrives. It goes when
  whoever registered it is unloaded. A part with `(documents read)` may register one. It runs on an ordinary thread and not a
  parallel one, which cannot be ended safely (#935), so a long one takes turns from the loop. However many there are, together they take one thread's turns, or
  a letter that is typed as a long document opens waits for each of them (#1085).

## 11. Invariants, each with its test

| Invariant | Test |
|---|---|
| The kernel holds documents, names, and Stop, and has no window | layering test over the package (#878) |
| Every export is contracted and has a running example | export test over each module (#878) |
| Only the boxes of §2 rule 3 are mutable | the expanded-code scan of §2.3 |
| A change taken back gives an `equal?` document | rackcheck, over random edits of a text (`rackmac-parts/tests/documents-test.rkt`) |
| Undo after any run returns each changed document to its value before the run | the same file |
| Load then unload leaves an `equal?` registry | one case per built-in, and random registrations |
| Every kind presents as text | one test over the registry's document kinds' examples |
| Resolution is independent of load order | rackcheck: shuffle registration order, same `resolve` answers |
| A cancelled run changes nothing and records nothing | unit |
| Stop takes back what a run changed, even with breaks disabled | unit, with a body that loops in `parameterize-break #f` |
| A change made for an earlier version lands moved, or not at all | unit |
| A part's body over its hard budget is ended | unit |
| A part cannot get an owner, a grant, a name or a document that it was not given | one case for each row of §9.1, in `tests/loader-test.rkt`; the attacks of #851 to #856 are still to be written against parts |

## 12. Conditions carried from the five design notes

The five notes described the old core. These are their settled conditions that hold for the kernel, and where each
lands. A condition not listed here was about the old core's internals and goes with it.

### 12.1 COMMAND-ARGS-DESIGN

| Condition | Here |
|---|---|
| Every argument has a spec; a missing one is a syntax error | §7.1, as a type |
| Specs are data, readable by help and the palette; things that change over time are computed when asking | §7.2 (`#:default`, the type's candidates) |
| Prompts are one argument after another in the palette's field; Escape cancels the whole command (owner) | the asker service (SERVICES.md); cancel in §7.3 |
| A wrong answer does not close anything; the footer says what is wanted | the asker; the check is the type's (§7.3) |
| Help says "Asks for: a line number"; values from the selection are not listed | `command-asks-for` (§7.1) leaves out `#:from-subject` |
| A choice can allow a new value | the presentation type's `read` (PRESENTATIONS.md) |
| Answers are values, checked; `#f` is cancel; running out raises; a test opens nothing | §7.3 |
| With nothing that can ask, asking raises naming the command; never a dialog | §7.6 |
| Cancel is not an `exn`; before any body it runs nothing (no hook, step or recent entry) | §7.3 |
| A cancel after an outer body started still runs `after-command` | dissolved: a body cannot cause asking (§7.8), so no cancel happens after a body starts |
| A direct call of a command runs no hooks and records nothing | the plain procedure (§7.1, §7.8) |
| Recording format `name`, `(run name v ...)`, `(extend-selection step)`; recorded values are readable data; paths as strings; old steps still read | §7.9 |
| The selection is never stored in a step; it is re-read on replay | §7.9, `#:from-subject` |
| The palette is never the last command; the command chosen in it is | `last-run` (§10.1) |
| No Repeat in that piece | Repeat is a command over `last-run` (SERVICES.md) |

### 12.2 COMMAND-CONTEXT-DESIGN

| Condition | Here |
|---|---|
| A command edits the document it started in, even if focus moves while it asks | §7.4: the context is captured at invocation |
| What a person does while a command waits is a top-level command of its own | §7.4, §7.3 step 4 |
| The context is captured before the asking | §7.4 |
| The context dies with the command; a thread made in a command does not keep a stale tab | dissolved: there is no current-document reader; a task closes over its context's values |
| A tab closed during a command: the command never sees a closed tab | §7.4: the check when answers arrive; during a body, nothing else runs on the loop |
| `call-with-current-buffer` runs a command against a tab that is not focused | `make-context` with a `#:view` (§7.7) |
| Stepping out costs nothing at idle (< 1 µs per event) | dissolved: no dispatcher wrapper; the time of a key (§10.2) covers the path |

### 12.3 REGION-KEYMAP-DESIGN

| Condition | Here |
|---|---|
| A region is a name; ranges come from providers asked at the position, or from decoration sets naming the region | §8.6 |
| Providers are pure readers of the structure and position, and cost nothing on keystrokes that type text | §8.6 |
| "Holds the caret" is `from ≤ p ≤ to`, at the selection's start | §8.6 |
| Lookup: regions innermost first (decoration before provider on a tie), then modes, the kind chain, everywhere; within a level, a kind-scoped binding first | §8.2, §8.1 (`#:kind`) |
| A keymap belongs to a region's name, never to a range | §8.5: key bindings are entries scoped by `in-region` |
| A region's command that does not apply does nothing; the key does not pass down | §7.5 |
| Bindings and providers are undone on unload | §9.3 |
| The lookup cache: names, not bindings; keyed on the value (`eq?`), position, kind and registry generation | §8.6 |
| Command-click: innermost first, until one takes it; hover: every handler, first cursor wins; context-menu items from every region, innermost first, before the app's groups; one failing handler is reported and skipped | PRESENTATIONS.md (events on a presentation); the invoker in §9.2 |
| A step started by a region's key is recorded as the key, and Repeat and replay resolve it at the caret (Enter and Tab repeat as in Word, owner 2026-12-18) | §7.9 `(key "Tab")`; `invocation-key` (§7.7) |
| Regions bind only keys that reach the key service (not letters, arrows, Backspace) | the key service and the text view (SERVICES.md, rally DESIGN) |

### 12.4 EXT-LOADER-DESIGN

| Condition | Here |
|---|---|
| An extension is a file or a folder with `main.rkt`; built-ins and the person's follow one rule | TRUST.md's loader |
| A feature’s kind, look, and commands live in the part that owns them. Shared code that is no feature, such as a parser, may be a library | the part that owns the feature |
| Load order: essential first, then priority, then name, declared as data, not run | TRUST.md's manifest |
| Each owner has a custodian; unload undoes registrations newest first, reports a failing undo, shuts the custodian, is idempotent | §9.3 |
| Timers stop on unload | §9.3 step 3; extension timers are `schedule-after` (§10.4), owned |
| Work an extension does later (from a command or hook) is attributed to it, and its registrations are recorded | §9.2: every entry is owned, and `call-as-owner` is the only door |
| A namespace per extension is too slow at launch (5-6 ms each); built-ins share one | TRUST.md's loader |
| A failing built-in is recorded, the person is told, and nothing stops the launch | §9.3 `load-owner!` returns `'failed`; the reporter; the shell shows it (SERVICES.md) |
| A launch hook runs once, after the built-ins and the person's files load, before any document opens | the hook `kernel-started` (§4.6) |
| Who may unload: not another extension | §9.1, property 6 (now enforced, no longer "theatre", because the owner is unforgeable) |

### 12.5 TEXT-API-DESIGN

| Condition | Here |
|---|---|
| The text model is public API through one door, with contracts; constructors never bare | §3.7, §2 rule 1 |
| Hot readers may be bare, each named with its measured reason (contracts cost +11 to +25 % there) | dissolved: the text model is `rally-text`'s, and no reader of the kernel's is bare |
| Formatted or Source has one home, not two copies kept equal by hand | §3.5: `view-state-presentation` |
| A split pane keeps its own presentation | §3.5: each view has its own |

## 13. Questions put to the owner

All three are decided; the page follows the answers.

1. **Scope order** (§8.4): decided 2026-12-21, narrower scope first, then who.
2. **The package's name** (§1): decided 2026-12-21, `rackmac-kernel`.
3. **Asking only before the body** (§7.3): decided 2026-12-21, a command never asks mid-run; a later answer is a
   follow-up invocation.

## 14. What stage 1 builds, in order

| Issue | Builds | From this page |
|---|---|---|
| #878 | the package, layering test, contract and documentation gate | §1, §2 |
| #879 | `gen:document`, kinds, records, the workspace, the text kind | §3 |
| #880 | changes, transactions, the store, commit, stream, history | §4 |
| #881 | the registry, kinds, entries, owners, sites, wraps | §6, §9.1, §9.2 |
| #882 | scopes, the chain, `resolve`, settings, keys, regions | §8 |
| #883 | `define-command`, arguments by type, context, invocations, steps | §7 |
| #884 | typed hooks | §4.6 |
| #885 | the loop, Stop with rollback, budgets | §10.1 to §10.3 |
| #886 | tasks, derived values, the place pool | §10.4 |
| #887 | load and unload; nothing runs before its owner and limits exist | §9.3, TRUST.md |

The presentation half (§5) is built with #879 and #883, against PRESENTATIONS.md.

## 15. What building it changed (Core 1, 2026-12-21)

The sections above are corrected; this is the list, with the reasons. No decision of §13 changed. The manual's
contracts are the exact ones. The rows on transactions, the commit log, changes and derived values describe the kernel as it was on 2026-12-21. The design now is that the kernel holds the documents (§3, §4).

| Was | Is | Why |
|---|---|---|
| `transaction`, `origin`, `context` transparent | opaque and `#:sealed` (§2 rule 2) | `struct-info` of a transparent struct, or a subtype of an open one, let any extension sign a change as another owner or as the person |
| the commit log's ring a box of its own | in the store's value (§2 rule 3) | the workspace and its log change in one step; the third box is the invoker's strikes and reports |
| `message` took `#:owner` | `make-message` does not (§3.5) | no public binding takes an owner |
| changes had no word for "leaves the file as it was" | `change-neutral?`, `content-version` (§3.4, §4.1) | a word count must not mark a note as modified |
| modes "added to a view's or document's modes" | fields, and `mode-change` (§3.4, §3.5, §4.1) | they had no place to live |
| the settings kind left open | in the kernel, as data; the `#lang` file is the service's (§3.6) | `setting-ref` reads it, so it cannot come from an extension |
| a hook was one kind | `hook` and `hook-entry` (§4.6) | a declaration resolves; its functions all run |
| `current-answers` public | only `call-with-answers` (§7.3) | an extension could have answered for the person |
| the first argument was the subject by default (PRESENTATIONS.md §8.2) | `#:from-subject` says it (§7.2) | a command changed what it asked for when its arguments were reordered |
| `(listof T)` and `#:each?` | `#:many` (§7.2) | a presentation type is a named value, and `listof` of one is a contract |
| `start-kernel!` started the loop | the loop always runs; it says "everything is loaded" (§10.1) | loading commits |
| Stop's rollback one transaction | a commit per inverse, histories restored (§10.3) | a run may have changed several roots |
| `#:place? #t` | `#:compute (list module 'function)`, `place-apply` (§10.4) | a closure cannot be sent to a place |
| tasks on ordinary threads | on parallel threads (§10.4) | measured: 1.0 ms against 0.2 ms at the 99th percentile |

**Not built in Core 1:** `write-file-atomically` (built since as `file-write!`, §9.5), and the services themselves (Core 2). The kernel calls
the asker, the reporter and the clock through their slots, and with none registered it asks nobody, keeps the reports
(`recent-reports`) and uses the system's clock.

**The gaps that stage 1 left**, #918 (a part's own methods ran as their caller) and #919 (it could read every open document), are closed by §9.
