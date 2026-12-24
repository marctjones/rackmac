# The kernel

_Status: signed by the owner on 2026-12-21 (issue #872, milestone Core 0). It specifies the kernel that
[ARCHITECTURE.md](ARCHITECTURE.md) adopts ([DECISIONS.md](DECISIONS.md), entry 1). Stage 1 (milestone Core 1) built it
as `rackmac-kernel/`, and this page was corrected where building it showed a gap; §15 lists those corrections with
their reasons. Its manual, `rackmac-kernel/scribblings/`, has every public binding with a running example. Where this
page and an older design note disagree, this page wins. The five notes it replaced (`COMMAND-ARGS-DESIGN.md`,
`COMMAND-CONTEXT-DESIGN.md`, `REGION-KEYMAP-DESIGN.md`, `EXT-LOADER-DESIGN.md`, `TEXT-API-DESIGN.md`) are deleted; §12
carries every condition of theirs that outlives the old core, and git history keeps them._

The kernel is the seven concepts of ARCHITECTURE.md §2 as code: one package, no GUI, a contract on every public
binding. This page gives each public binding its contract, with Racket sketches. The sketches are the shape, not the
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

Contracts are written as they go in `contract-out`. `docref?`, `owner?` and the other predicates are the kernel's own.

## 1. The package

**Name:** `rackmac-kernel` (owner, 2026-12-21; DECISIONS.md, entry 15).

```
rackmac-kernel/
  info.rkt
  main.rkt            ; re-exports the public modules
  value.rkt           ; 1  Value: docref, gen:document, document kinds, documents, the workspace, the text kind
  transaction.rkt     ; 2  Transaction, the pure half: gen:change, transactions, applying one, history
  store.rkt           ; 2  Transaction, the running half: the store, commit!, the stream
  presentation.rkt    ; 3  Presentation: gen:presentable (PRESENTATIONS.md)
  presented.rkt       ; 3  presented, address, subject
  presentation-type.rkt ; 3  presentation types
  presentations.rkt   ; 3  richer presentations, as registry data
  command.rkt         ; 4  Command: define-command, arguments, context, invocation, recording steps
  registry.rkt        ; 5  Registry: the registry value, kinds, entries, wraps, services
  scope.rkt           ; 5  Scope: scopes, the scope chain, resolve, settings, keys
  owner.rkt           ; 6  Parts and grants: owners, unloading, limits, exceptions
  loader.rkt          ; 6  loading a part in its compartment (§9.4), approvals, the start and safe mode (§9.6)
  window.rkt          ; for the program with the window, and not in main.rkt: libraries for parts, and a part's code on the window's thread (§9.7)
  part/               ; the part language, and the libraries as a part gets them (REDESIGN.md §3.5)
  hook.rkt            ; 7  Time: hooks
  time.rkt            ; 7  Time: the command loop, Stop, budgets, tasks, derived values
  private/            ; the implementation, with plain provides; the public modules put the contracts on
  scribblings/        ; one Scribble manual, a section per concept
  tests/              ; rackunit and rackcheck, headless
  bench/              ; keystroke.rkt, the gate of §10.2
```

**It may require:** `racket/base`, `racket/contract`, `racket/generic`, `racket/match`, `racket/list`,
`racket/treelist`, `racket/set`, `syntax/parse` (for its macros), `rackcheck` in tests, and the text package
([DECISIONS.md](DECISIONS.md), entry 4: the rope and edit model, `rally-text` in Rally's
repository). For the network door (§9.5) also `racket/tcp`, and `openssl`, which is loaded when a part first makes a connection with TLS. **It never requires** the rest of Rally, `racket/gui`, `racket/draw`, `racket/class`,
`ffi/unsafe`, or any `rackmac` module. A layering test over every module of the package holds this (#878).

**Module order.** A public module requires only modules of `private/`, and only `main.rkt` requires a public one. The
modules of `private/` are in one order, listed in `tests/layering-test.rkt`, and each requires only modules before it:
presentable, value, transaction, registry, resolve, invoker, compartment, register, home, places, kinds, presentation type, store,
hook, command, loop, task, doors, libraries, part, question, loader, start (the list has them all). Only `part` requires anything of `part/`, whose language requires `compartment`. A new module takes a place in that list.

## 2. Conventions

These follow the idiomatic-racket rules and `DATA-IDIOMS.md`, and each has a check.

1. **Every exported binding is under `contract-out`**, with a real contract. Exceptions are named one by one in the
   contract test's list, each with its reason. The only reason accepted is a measured cost on a hot path, as
   TEXT-API's three text readers were (§12.5). Struct predicates and accessors are exported through
   `struct-out` inside `contract-out` with field contracts; constructors are never bare.
2. **Values are immutable.** Structs are immutable and `#:transparent` unless they hide a representation (then
   `#:authentic`, with `gen:equal+hash` where equality matters). **A struct whose fields say who did something, or what
   someone may do, is opaque and `#:sealed`** (`origin`, `transaction`, `context`): `struct-info` on a transparent one,
   or a subtype of an open one, hands any code a constructor. No mutable struct field and no `set!` outside the three
   boxes of rule 3.
3. **The kernel holds exactly three pieces of mutable state:** the store's box (§4.4), the registry's box (§6.1)
   and the invoker's log of strikes and recent reports (§9.2, §7.6). The recent commits and runs (§4.6, §10.1) are in
   the store's value, so one update changes them with the workspace. Owners hold no mutable state: what an owner
   registered is found in the registry by its owner field (§9.3). `tests/layering-test.rkt` reads the modules and fails
   on any other `set!`, `box`, mutable hash or mutable struct field. (The loop's queue is the argument of a thread's
   loop, §10.1.) Since 2026-12-24 there is also one box in each kept cell (`private/cell.rkt`, [REDESIGN.md](REDESIGN.md)
   §3.12). The store's box goes when documents become a part.
4. **Ambient context is a parameter**: the owner, the run, the answers a test supplies. The parameters are private; what
   is public reads them (`current-owner`, `current-run-id`) or binds one for a call (`call-with-answers`). Never a
   module-level variable.
5. **Errors** are raised with `raise-argument-error` and its relatives, or by contracts. The kernel defines
   `exn:fail:kernel` and four subtypes: `exn:fail:kernel:stale` (a commit against a moved-on version),
   `exn:fail:kernel:unknown` (no such entry), `exn:fail:kernel:refused` (a filter refused, or a grant is missing),
   `exn:fail:kernel:owner` (an owner's code failed; it holds the owner and the cause).
   Cancel and Stop are not `exn:fail` (§7.3, §9.3).
6. **Every public binding has a Scribble entry with a running `@examples` block**, and a test checks that each
   export of each module has one (#878).
7. **Tests need no window.** Every module has `(module+ test ...)` cases or a file under `tests/`, and the
   invariants in §11 have rackcheck properties.

## 3. Value (`value.rkt`)

### 3.1 Roots and docrefs

A **root** is something a transaction can name: one open document, or the workspace.

```racket
(struct docref (n) #:authentic
  #:methods gen:equal+hash
  [(define (equal-proc a b rec) (= (docref-n a) (docref-n b)))
   (define (hash-proc a rec) (docref-n a))
   (define (hash2-proc a rec) (docref-n a))]
  #:property prop:custom-write
  (lambda (d port mode) (fprintf port "#<docref:~a>" (docref-n d))))
```

| Binding | Contract | Tier | Note |
|---|---|---|---|
| `docref?` | `(-> any/c boolean?)` | E | |
| `root?` | `(-> any/c boolean?)` | E | `(or/c docref? 'workspace)` |
| `settings-docref` | `docref?` | E | the person's settings document, always open (§3.6) |

A docref is made only by the kernel, when a document opens (§3.5), and is never reused in one run. It does not survive
a restart; recovery and recordings name a document by its source path (`SERVICES.md`, recovery).
`workspace-next-docref` gives the docref the next opened document will have, so a list of transactions can open a
document and change it.

### 3.2 `gen:document`

A document value is any immutable struct that implements `gen:document` and `gen:presentable`
(`PRESENTATIONS.md`).

```racket
(define-generics document
  (document-encode document)            ; -> bytes?
  (document-summary document))          ; -> string?, one line, for lists and Explain
```

| Binding | Contract | Tier |
|---|---|---|
| `gen:document` | the generic interface | E |
| `document?` | `(-> any/c boolean?)` | E |
| `document-encode` | `(-> document? bytes?)` | E |
| `document-summary` | `(-> document? string?)` | E |

Decoding has no value to dispatch on, so it belongs to the document kind (§3.3). `document-encode` is pure, and it
is what the save service writes. A kind whose file is not bytes-in, bytes-out (none today) is a question for
`SERVICES.md`'s save service, not a reason to add I/O here.

### 3.3 Document kinds

A document kind is a registry entry of the built-in kind `document-kind` (§6.4).

```racket
(struct document-kind
  (name          ; symbol?, e.g. 'text, 'markdown, 'table
   parent        ; (or/c #f symbol?): 'markdown's parent is 'text
   value/c       ; flat-contract?: what a value of this kind is
   decode        ; (bytes? #:source (or/c #f path?) -> value/c)
   empty         ; (-> value/c): a new, empty document
   files         ; (listof string?): glob patterns this kind opens, e.g. '("*.md" "*.markdown")
   examples      ; (non-empty-listof value/c): for the one test over every kind
   doc           ; string?: one paragraph for Explain
   round-trip    ; (or/c 'exact 'lossy)
   type          ; (or/c #f symbol?): the presentation type its values have; default 'document's
   generator     ; #f, or a rackcheck generator the one test also uses
   place-message) ; (or/c #f (-> value/c any/c)): the value as a place message (§10.4)
  #:transparent)
```

| Binding | Contract | Tier |
|---|---|---|
| `make-document-kind` | `(->* (symbol? #:value/c flat-contract? #:decode (->* (bytes?) (#:source (or/c #f path?)) any/c) #:empty (-> any/c) #:examples (non-empty-listof any/c) #:doc string?) (#:parent (or/c #f symbol?) #:files (listof string?) #:round-trip (or/c 'exact 'lossy) #:type (or/c #f symbol?) #:generator any/c #:place-message (or/c #f (-> any/c any/c))) document-kind?)` | E |
| `document-kind?` and its accessors | through `struct-out` | E |
| `kind-ancestors` | `(-> symbol? registry? (listof symbol?))` | E |

`make-document-kind` checks that every example satisfies `value/c`, `document?` and `presentable?`, and that
`(decode (document-encode e))` is `equal?` to `e` for each example. A kind whose round trip is lossy by design
(a Word file read into a model) says so with `#:round-trip 'lossy`, and the check then compares
`present-text` of both. Registering the kind (`register!`, §6.3) is what makes it exist; `make-document-kind` only
builds the value.

`kind-ancestors` gives the kind and its parents, nearest first (`'(markdown text)`). The scope chain uses it
(§8.2).

### 3.4 Documents

A **document** is the record the workspace keeps for one open value.

```racket
(struct document-record
  (ref           ; docref?
   kind          ; symbol?: a registered document-kind's name
   value         ; the kind's value/c
   source        ; (or/c #f path?): where it was read from and is saved to
   version       ; exact-nonnegative-integer?: +1 for every committed transaction on it
   content-version ; exact-nonnegative-integer?: the version of the last change that was not neutral (§4.1)
   saved-version ; (or/c #f exact-nonnegative-integer?): the content version that needs no saving (0 in a new one), #f when the content is on no disk
   modes         ; (listof symbol?): the modes on in it, most recently turned on first (§8.3)
   history)      ; history? (§4.7)
  #:transparent)
```

| Binding | Contract | Tier |
|---|---|---|
| `document-record?` and accessors | `struct-out` | E |
| `document-modified?` | `(-> document-record? boolean?)` | E |

Only `transaction.rkt` builds a record. An extension reads them; it changes one only by a transaction.

### 3.5 The workspace

The workspace is one immutable value holding everything that is open.

```racket
(struct workspace
  (documents     ; (immutable-hash/c docref? document-record?)
   order         ; (treelist/c docref?): the order documents were opened, for lists
   layout        ; any/c satisfying the layout contract that the shell registers (SERVICES.md)
   focus         ; (or/c #f view-id?): the focused view
   views         ; (immutable-hash/c view-id? view-state?)
   messages      ; (treelist/c message?): bounded, newest last
   version       ; exact-nonnegative-integer?
   history       ; history?: the workspace's own (§4.7)
   next)         ; exact-nonnegative-integer?: the next docref's number
  #:transparent)

(struct view-state
  (ref           ; docref?: the document shown
   presentation  ; symbol?: which presentation of the kind ('text, 'formatted, 'grid ...)
   selection     ; any/c satisfying the presentation's selection contract (PRESENTATIONS.md)
   scroll        ; any/c, the presentation's own
   modes)        ; (listof symbol?): the modes on in this view
  #:transparent)
```

| Binding | Contract | Tier |
|---|---|---|
| `workspace?` and accessors | `struct-out` | E |
| `view-state?` and accessors | `struct-out` | E |
| `view-id?` | `(-> any/c boolean?)` | E |
| `workspace-document` | `(-> workspace? docref? (or/c #f document-record?))` | E |
| `workspace-ref` | `(-> workspace? root? any/c)` | E: the root's value, a document's value or the workspace itself |
| `make-view-state` | `(->* (docref?) (#:presentation symbol? #:selection any/c #:scroll any/c #:modes (listof symbol?)) view-state?)` | E |
| `make-message` | `(->* (string?) (#:level (or/c 'info 'warning 'error)) message?)` | E: its owner is the running one, never an argument |
| `message?` and accessors | `struct-out` | E |

**Selections live in views, not in documents.** Two panes on one note are two views with two carets on one value.
A text change maps every view's selection on that document through the change (§4.4, step 5). This replaces the
text package's selection inside its editor state for the kernel's purposes; the text package keeps its own
selection for Rally's standalone fields (§3.7).

**"Formatted or Source" is a view's presentation, not a document field.** It has one home, `view-state-presentation`,
which closes the two-copies problem TEXT-API found (§12.5).

### 3.6 Settings are a document

The person's settings file (`settings.rkt` in `#lang rackmac/settings`, parsed and never evaluated, as decided on
2026-10-17) is a document of kind `settings`, opened at start and never closed. Its docref is `settings-docref`. It is
in the workspace from the first moment (it is in `documents`, not in `order`), and cannot be closed. The kind is the
kernel's own, since the kernel resolves settings (§8.4): `(settings-lines v)` gives its lines, each a `setting-line`
with a name, a value, a scope and a line number, and `setting-change` and `setting-removal` make the changes. The
kernel writes the kind as plain data, `(rackmac-settings 1 ...)`; the settings service reads and writes the person's
`#lang` file (Core 2). A settings change is a transaction on it, so it has undo, recording, the stream and save like
any edit. Setting definitions (name, contract, default, scope it may take) are registry entries of kind `setting`
(§6.4). Resolution of a setting's value is §8.4.

### 3.7 The text kind

The kernel ships one document kind for people's documents, `text`. Every other kind, `markdown` included, is
registered by an extension or service.

```racket
(struct text-value
  (text          ; text?: the rope (text package)
   properties    ; property-set?: text properties, mapped through changes
   fields)       ; (immutable-hasheq/c symbol? any/c): derived fields by name (§10.4)
  #:transparent
  #:methods gen:document [...]
  #:methods gen:presentable [...])

(struct text-change
  (edits         ; (listof (list/c natural? natural? string?)): from, to, inserted, in the old text
   effects)      ; (listof effect?): typed messages (`set-field`, `remove-field`, the text package's own)
  #:transparent
  #:methods gen:change [...])
```

| Binding | Contract | Tier |
|---|---|---|
| `text-kind` | `document-kind?` | E |
| `text-value?` and accessors | `struct-out` | E |
| `text-change` | `(->* ((listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))) (#:effects (listof effect?)) text-change?)` | E |
| `text-value-string` | `(-> text-value? string?)` | E |
| `text-value-length` | `(-> text-value? exact-nonnegative-integer?)` | E, bare (hot) |
| `text-value-ref` | `(-> text-value? exact-nonnegative-integer? exact-nonnegative-integer? string?)` | E, bare (hot) |
| `text-value-field` | `(-> text-value? symbol? any/c)` | E |

The text package's rope, change sets, markers, properties and decorations are the implementation. Stage 1 splits
the text package's `editor-state` into the document part (text, properties, fields) and the selection, which the
kernel keeps in `view-state` (#879). The text package's own `history-extension` stays for standalone use; inside
the kernel, history is the kernel's (§4.7) for every kind alike.

## 4. Transaction (`transaction.rkt`)

### 4.1 Changes

A change is a described edit of one value.

```racket
(define-generics change
  (change-apply change value)          ; -> (values new-value inverse-change)
  (change-rebase change over)          ; -> (or/c #f change?): this change moved past `over`, or #f
  (change-merge change later)          ; -> (or/c #f change?): one change doing both, for undo grouping
  (change-neutral? change)             ; -> boolean?: it leaves what a save would write as it was
  (change-map-selection change selection) ; -> a view's selection, moved through the change
  #:fallbacks
  [(define (change-rebase c over) #f)
   (define (change-merge c later) #f)
   (define (change-neutral? c) #f)
   (define (change-map-selection c selection) selection)])
```

| Binding | Contract | Tier |
|---|---|---|
| `gen:change`, `change?` | | E |
| `change-apply` | `(-> change? any/c (values any/c change?))` | E |
| `change-rebase` | `(-> change? change? (or/c #f change?))` | E |
| `change-merge` | `(-> change? change? (or/c #f change?))` | E |
| `change-neutral?` | `(-> change? boolean?)` | E: a derived field's, for one; it does not make a document modified |
| `change-map-selection` | `(-> change? any/c any/c)` | E |
| `change-sequence` | `(-> (listof change?) change?)` | E: several changes as one |

`change-apply` returns the inverse with the new value, computed against the value it was applied to, so undo never
needs the kind to invert after the fact. `change-rebase` lets a worker's result land after the person typed
(§10.3); a kind that cannot rebase returns `#f` and the commit is refused as stale. `change-merge` lets typing
group into one undo step.

The kernel defines the workspace's own changes:

| Change | Does |
|---|---|
| `(open-change kind value source)` | adds a document record with a fresh docref; inverse is `close-change` |
| `(close-change ref)` | removes it and its views; inverse reopens the same record |
| `(view-change id view-state)` | adds, replaces or (`#f`) removes a view |
| `(focus-change id)` | moves focus |
| `(layout-change layout)` | replaces the layout value |
| `(message-change message)` | appends a message (not in undo) |
| `(saved-change ref version)` | records that `version` is on disk, or with `#f` that the content is on none, as recovered work is (not in undo) |
| `(source-change ref source)` | records where the document is read from and saved to |
| `(mode-change ref-or-view-id mode on?)` | turns a mode on or off (§8.3) |

### 4.2 Transactions

```racket
(struct transaction            ; built only with make-transaction
  (root          ; root?: what changes
   change        ; change?
   base          ; exact-nonnegative-integer?: the root's version the change was computed against
   label         ; (or/c #f string?): the Undo menu's words, e.g. "Typing", "Rename Heading"
   undoable?     ; boolean?: #f for derived data, messages, saved marks
   origin)       ; origin?
  #:sealed)      ; and opaque, as origin is (§2 rule 2)

(struct origin
  (owner         ; owner?: whose code built it
   event         ; (or/c #f 'person): a command run that a person's key, click or menu started
   command       ; (or/c #f symbol?): the command it came from
   run)          ; (or/c #f exact-nonnegative-integer?): the id of the command run it is part of
  #:sealed)
```

| Binding | Contract | Tier |
|---|---|---|
| `make-transaction` | `(->* (root? change? #:base exact-nonnegative-integer?) (#:label (or/c #f string?) #:undoable? boolean?) transaction?)` | E |
| `transaction?` and accessors | `struct-out` | E |
| `origin?` and accessors | `struct-out` | E |

**The origin is never given by extension code.** The constructor fills it from the running owner and run (§7, §9),
which only the kernel sets (§9.2). When a filter rewrites a transaction, the root, base and origin stay the first
one's. TRUST.md relies on this: a person's own edits of `init.rkt` are told apart from an extension's by
`origin-event`.

### 4.3 Applying is pure

| Binding | Contract | Tier |
|---|---|---|
| `apply-transaction` | `(-> workspace? transaction? (values workspace? transaction?))` | S |

`apply-transaction` gives the new workspace and the inverse transaction. It checks `base` against the root's version
and raises `exn:fail:kernel:stale` on a mismatch. It touches no box; tests call it directly to compare values.

### 4.4 The store and `commit!`

The store is one box holding the current workspace. It is the only way the running editor's state changes.

| Binding | Contract | Tier |
|---|---|---|
| `current-workspace` | `(-> workspace?)` | E: a snapshot, free and lock-free |
| `commit!` | `(-> (or/c transaction? (listof transaction?)) (or/c 'committed 'stale 'gone))` | E |
| `store-evt` | `(-> exact-nonnegative-integer? evt?)` | S: ready when the workspace version passes the given one; its value is the workspace |

`commit!`, in order:

1. Each transaction's root still exists, else `'gone` (a worker's document was closed).
2. Each `base` equals the root's version. If not, the kernel tries `change-rebase` over every change committed since
   `base` (from the commit log); if any step gives `#f`, `'stale`.
3. Filters run (§4.6). A filter may rewrite a transaction or refuse it. A refusal raises `exn:fail:kernel:refused`
   in a command's run, and returns `'stale` to a task.
4. `apply-transaction` for each, in order. A list commits all or nothing.
5. Every view on a changed text document has its selection mapped through the change.
6. The new workspace goes into the box with `box-cas!`. Commits happen only on the kernel loop's thread (§10.1), so
   the box never holds anything but what was read; the compare-and-set is there so a violation fails loudly in a test,
   not silently. `box-cas!` may also fail for no reason (on ARM), with the box unchanged: that is tried again, and is no
   violation (#924).
7. The commit is appended to the log, joined to its run's undo group (§4.7), and the listeners run (§4.6).

**A part's authority.** Its commits are refused unless every transaction is on the document its run was given, or is a
`message-change` whose message is its own; with `(documents change)` it may change any open document.

A worker never calls `commit!` directly: `task-commit!` sends the transaction to the loop (§10.3). Calling `commit!`
from any thread but the loop's raises.

### 4.5 One stream

Every committed transaction, of every kind, on every root, goes through steps 1 to 7. So everything that reacts to
change reads one stream: undo and redo, Stop's rollback, recording and playback, autosave and recovery, the shell's
redraw, listeners and filters. There is no second path for "text-only" or "settings-only" changes.

### 4.6 Listeners, filters and the log

Both are registry entries (§6.4), so unloading their owner removes them, and both run through the one invoker
(`call-as-owner`, §9.2) with a budget (§10.2).

```racket
;; kind 'commit-filter: (transaction workspace) -> (or/c transaction? #f)   ; #f refuses
;; kind 'commit-listener: (commit) -> void?                                 ; side effects only here
(struct commit (seq transaction inverse before after time) #:transparent)
```

A filter that raises, or gives something that is not a transaction, is reported and passed over: one broken extension
must not make every document read-only.

| Binding | Contract | Tier |
|---|---|---|
| `commit?` and accessors | `struct-out` | E |
| `recent-commits` | `(-> exact-nonnegative-integer? (listof commit?))` | S |

- **Filters** are scoped (§8): a filter registered with `(in-kind 'markdown)` sees only transactions on Markdown
  documents. They run in scope order, innermost first. A filter must be pure: it reads the transaction and the
  workspace and returns a transaction. A part's filter takes `(documents change)` (§9.1).
- **Listeners** run after the box has the new value, in registration order, on the loop thread, each under its
  owner. A listener that raises is reported (§7.6, reporter) and skipped; the others still run. A listener that
  needs to change something commits a new transaction; it never mutates.
- **The log** is a ring of the last N commits (setting `kernel.commit-log-size`, default 10,000), in the store's
  value. It serves `change-rebase` (step 2) and services that started late. Recording keeps its own copy
  (`SERVICES.md`).
- **Typed hooks** (#884, `hook.rkt`) are two registry kinds: `hook`, a declaration (`hook-spec?`: a name and a
  contract for each argument), and `hook-entry`, a function added to one. `(define-hook file-changed [path path?]
  #:doc "...")` declares, `add-hook!` adds and `run-hook` calls each function under its owner. A function that cannot
  take the arguments is refused when it is added, and a hook is run only by the owner that declared it, a service, the
  person or the kernel. A hook is for events that are not commits (the app started, a file changed on disk). A hook
  name that is not declared when an entry registers is refused, and an entry may register before the declaring
  extension loads only by naming the declaring owner (`#:declared-by`, #722).

### 4.7 History, undo and groups

Each root has a history: a tree of undo steps, as the text package's is, with Redo along the newest branch.

```racket
(struct history (...) #:authentic)   ; an immutable tree of steps; opaque outside the kernel
```

| Binding | Contract | Tier |
|---|---|---|
| `history?` | | E |
| `undo-transaction` | `(-> workspace? root? (or/c #f transaction?))` | E: `#f` when nothing to undo |
| `redo-transaction` | `(-> workspace? root? (or/c #f transaction?))` | E |
| `history-labels` | `(-> workspace? root? (values (listof string?) (listof string?)))` | E: undo and redo labels, newest first |

- **One command run is one undo step per root it changed**, whatever number of transactions it committed. A run
  that changes two documents leaves one step in each; Undo in either undoes that document's part.
- **Typing groups** by `change-merge` when two consecutive runs are the same command, on the same root, from a
  person, within the setting `kernel.typing-group-ms` (default 500). A text merges only an edit that touches what the
  step before changed, so typing in two places is two steps.
- Transactions with `undoable? #f` (derived data, messages, saved marks) are never steps, and undo rebases over them.
- **Undo and Redo are commands** like any other: they commit the transaction `undo-transaction` gives, labelled
  "Undo Typing". Undo works across both panes of a split (decided 2026-12-13), because history is the document's,
  not the view's.
- The workspace root has its own history: closing a tab, a layout change and a focus change are undoable there
  ("Undo Close Tab"). Which history the Undo key reaches is the key service's choice; the default is the focused
  view's document, then the workspace.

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

**Registry changes are not transactions.** They are not undone by Undo; they are undone by unloading their owner.
The registry is in its own box because a registration is code arriving, not a document changing. ARCHITECTURE.md
§7's rule ("no `set!` outside the registry's box and the transaction log") names exactly these two.

### 6.2 Kinds are entries

```racket
(struct registry-kind
  (name key/c value/c combine doc role prepare)
  #:transparent)
;; combine: 'resolve (one entry wins by scope, §8), or 'all (every entry applies, e.g. listeners, menu items)
;; role: 'callback, 'command, 'service, 'data or 'task: the budget the procedures in its values run under (§10.2)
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
| `setting` | symbol | `setting-spec?` (§8.4) | resolve |
| `setting-value` | symbol | any, checked against the setting's contract | resolve |
| `key-binding` | key chord (`key-chord?`, §8.5) | `invocation-template?` (§7.7) | resolve |
| `region-provider` | symbol (the region's name) | `(-> any/c exact-nonnegative-integer? (or/c #f (cons/c natural? natural?)))` | all |
| `mode` | symbol | `mode-spec?` (§8.3) | resolve |
| `hook` | symbol | `hook-spec?` | resolve |
| `hook-entry` | symbol (the hook's name) | an owned procedure | all |
| `presentation`, `inline-presentation` | symbol | PRESENTATIONS.md §9 | all |
| `commit-filter` | symbol | owned `(-> transaction? workspace? (or/c #f transaction?))` | all |
| `commit-listener` | symbol | owned `(-> commit? void?)` | all |
| `derived` | symbol | `derived-spec?` (§10.4) | all |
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
  #:applies (lambda (ctx) (text-value? (context-value ctx)))
  (define v (context-view ctx))
  (list (select-line-transaction ctx v n)))
```

- The form registers an entry of kind `command` keyed by the name, owned by the module's owner, with the site of the
  form.
- In the body, `ctx` is bound to the context (§7.4); the arguments are bound by name.
- Every argument is `[id type option ...]`, where `type` is an expression giving a `presentation-type?`. An
  argument without a type is a syntax error (`syntax-parse`, naming the argument).
- `#:title` and `#:help` are required. `#:repeatable? #f` keeps the command out of `last-run`; `#:scope` registers it
  in a scope.
- The body returns a transaction, a list of transactions and follow-up invocations, or `(void)` for none. The kernel
  commits them as part of the run (§9.4). A body may also call `commit!` itself, mid-run, when it must see its own
  change before going on; those commits join the same run.
- `define-command` also binds `name` to a plain procedure `(name ctx arg ...)` returning the transactions, which
  runs no hooks, records nothing and commits nothing: the form for tests and for one command calling another
  (§7.8).

| Binding | Contract | Tier |
|---|---|---|
| `define-command` | syntax | E |
| `command?` and accessors (`command-name`, `-title`, `-help`, `-arguments`, `-applies`, `-procedure`) | `struct-out` | E |
| `argument?` and accessors (`argument-name`, `-type`, `-prompt`, `-default`, `-optional?`) | `struct-out` | E |
| `make-command`, `make-argument` | what the form expands to, for a command made from data | E |
| `command-asks-for` | `(-> command? string?)` | E: "a line number, a heading" |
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
   view, a click). When the answers come, the invocation is queued with them, and the context captured at step 0 is
   used (§7.4).
5. **Cancel** (Escape, or an answer of `#f`) means nothing runs: no hook, no recording step, no recent entry, and no
   transaction. Cancel is the value `cancelled`, never an `exn`.

A command that needs a person's answer halfway (Quit asking about each unsaved document) returns, as its result, a
follow-up invocation (§7.7) instead of asking. The kernel queues it after the run commits. So the loop never waits on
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
   document      ; (or/c #f docref?): that view's document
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
| `context-setting` | `(-> context? symbol? any/c)` | E: §8.4, in this context's scope |
| `context-argument-address` | `(-> context? symbol? (or/c #f address? (listof (or/c #f address?))))` | E: where the argument's value lives, to change it there |
| `context-refresh` | `(-> context? context?)` | S: the same place in the current workspace |

- **`source` and `caller` cannot be claimed.** A context made by a part gets `'script` and the part's id,
  whatever it asked for, since `origin-event` says "a person did this" on its strength (§4.2).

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

### 7.6 The three services the kernel calls

| Service | Contract (sketch) | Called |
|---|---|---|
| `asker` | `(-> command? (listof argument?) context? (-> (or/c cancelled? list?) void?) void?)` | to fill missing arguments; answers by calling the given procedure, from any thread |
| `reporter` | `(-> report? void?)` | for errors, refusals, slow work, failed loads, Stop |
| `clock` | `(-> real?)` (milliseconds) | for budgets and grouping; replaced in tests |

They are services like any other (§7.6.1). With no asker registered (a headless test), asking raises "Go to Line asks
for a line number, and nothing here can ask: use call-with-answers". The kernel never opens a window. The rest of
the catalogue is `SERVICES.md`'s.

```racket
(struct report (level owner subject message detail) #:transparent)
;; level: 'error 'refused 'slow 'stopped 'load-failed 'info; subject: a command, kind or entry name
```

#### 7.6.1 Service slots and providers

A slot (kind `service-slot`) declares a service's contract, its default provider and a deadline per operation.
Several providers may register under one service name (kind `service`, one entry per provider name), each checked
against the slot's contract at `register!`.

| Binding | Contract | Tier |
|---|---|---|
| `service-ref` | `(-> symbol? scope-chain? any/c)` | E: the provider the setting `services.<name>` names, resolved in the chain (§8.4); the slot's default when that provider is not registered |
| `service-slot?`, `provider?`, `operation?` and accessors | `struct-out` | E |
| `make-service-slot` | name, contract, default; `#:deadline #:scopes #:operations #:cell-form #:cell-value #:doc` | S: the kernel's |
| `appoint-provider!`, `accept-provider!`, `restore-provider!`, `appointed-provider`, `ship-provider!` | | S: for a service with a cell |

- The provider's operations are owned procedures (§9.2). When one raises, breaks the slot's contract or misses its
  deadline, the invoker records a **strike** against the provider and answers that call from the default provider.
  After three strikes in a minute the slot uses the default for the rest of the session, and the reporter says so.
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

#### 7.6.2 The write primitive

_Built on 2026-12-24 as `file-write!` (§9.5), which raises when it fails. It does not flush to the disk before the rename, and has no replace call of its own on Windows (#865)._

Writing a file is the one piece of I/O the kernel owns, because recovery and save depend on it being right.

| Binding | Contract | Tier |
|---|---|---|
| `write-file-atomically` | `(-> capability? path? bytes? (or/c 'written (list/c 'failed string?)))` | S |

It writes a temporary file beside the target, flushes it to disk, and renames it over the target (a real replace on
Windows), and it needs a write capability for the path (TRUST.md). The save, autosave and recovery services request
it; they never write directly (#865).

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
| `run-command` | `(->* (symbol? context?) (#:arguments list?) (or/c 'done cancelled? 'not-applicable 'stopped))` | S: runs it on the loop and waits until its last follow-up has ended; raises what the command raised; for scripts and tests |
| `make-context` | `(->* (workspace?) (#:view (or/c #f view-id?) #:subject subject? #:source symbol?) context?)` | S: the shell makes contexts; tests too |

### 7.8 One command calling another

A body calls another command's plain procedure, with all its arguments given:
`(append (save ctx) (close-tab ctx))`. That runs the other body inside this run: no second run, no hooks, no
recording step, one undo step per root. Wraps on the called command apply, because the plain procedure resolves the
entry with its wraps at call time. A body may not cause asking; a missing argument in a nested call raises.

### 7.9 Recording steps

A run is recorded (by the recording service, from the run log, §10.1) as a readable S-expression:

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
| `in-document` | `(-> docref? scope?)` | E |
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
modes (a workspace transaction), and its entries, registered with `(in-mode 'name)`, start to match. A mode is an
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
for ⌘ or Ctrl). `resolve` gives the binding for one chord in a chain. Sequences, the Stop key, and how a person's
shortcuts file becomes entries are the key service's (`SERVICES.md`). The person's shortcuts are entries owned by the
person's owner, so they win at equal scope.

| Binding | Contract | Tier |
|---|---|---|
| `key-chord` | `(-> string? key-chord?)` | E: raises on a chord it cannot read |
| `key-chord?`, `key-chord->string` | | E |

### 8.6 Regions

A region is a name for a range of text that has its own behaviour (keys, menu items, settings). Its ranges come from
either of two places:

- a **region provider**, asked at the position: `(provider value position)` gives `(cons from to)` or `#f`. It must
  read only the text value and its derived fields (structure), as a structure provider must be a pure reader. Markdown's
  `list-item` provider is "the innermost block is a list item, or a paragraph or heading directly in one";
- a **decoration set** in a derived field whose style names the region (`#:region 'citation`). Its ranges move with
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
| Register a name that someone else registered first, in any scope (#936) | `(replace (<kind> <name>))` |
| Go round another's entry, or hear another's hook (#937) | `(wrap (<kind> <name>))` |
| Run another's command, bind a key to it, or read another's setting (#937) | `(call (<kind> <name>))`, unless the command is declared `#:open?` |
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
   run and its views, and nothing of the others, their messages or the history.
4. **The caller's clock rests** while another owner's code runs. So nobody pays for another's slowness, and no deadline ends another's work half-way.
5. **The kernel's code, called from a part,** runs outside the part's guard and custodian on a thread of the kernel's. Ending the part does not kill it
   half-way; Stop does end it.
6. A chain of parts calling each other may be 50 deep.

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

The design is [REDESIGN.md](REDESIGN.md) §3.3 and §3.5. Nothing of the shell is a part yet.

| Binding | Contract | Tier |
|---|---|---|
| `load-part!` | `(->* (path-string?) (#:from (or/c 'person 'installed 'shipped) #:approval (or/c #f approval?) #:limits limits? #:kept-in (or/c #f path-string?)) part?)` | S: no part may call it. An approval of other content is refused, and so is a part that is turned off |
| `read-part-manifest` | `(-> path-string? (values part-manifest? string?))` | S: what it asks for and its hash, for the prompt; runs nothing |
| `make-approval` | `(-> string? symbol? (listof request?) approval?)` | S |
| `part-started` | `(-> part? any/c)` | S: what the part's `start` returned |
| `call-part` | `(->* (part? procedure?) (#:deadline-ms (or/c #f (and/c real? positive?))) #:rest list? any)` | S: calls a procedure of the part's with another deadline than usual |
| `part-declaration`, `part-hash`, `part-owner`, `part-ended?` | from `part?` | S: the hash is of the manifest and all modules, SHA-256 in lower-case hex, for the approvals |
| `end-part!` | `(-> part? void?)` | S |
| `call-in-compartment`, `call-on-account` | `private/compartment.rkt` | K: as the part, behind its guard; and the kernel's own work on the part's account |

- **`private/part.rkt`** reads a part as data, compiles it and keeps it. A part is a folder with `part.rktd`, or one module, which needs no
  manifest. Its modules are the `.rkt` files in the folder itself, and one requires another by its file name.
- **`private/compartment.rkt`** is what it runs in. A failure, a missed deadline and the memory limit are reported and counted: the third missed deadline, or the memory limit, turns the part off.
- **Reading and compiling have the deadline and the memory limit too**, though not the guard. A part has no phase-1 code, but a `define-syntax-rule`
  that expands to itself never ends, and neither does reading a number of a hundred million digits.
- **A kept form** is trusted like the kernel's own code. It is good only for the same source, the same build of the language, the same Racket and the same
  place on disk. Whoever loads parts gives a folder that no part can write.
- **The guard** answers one question: whether something exists in the folders of Racket's own libraries, or what the current folder is, which Racket asks when a part's
  modules start.
- **Threads.** `start-work` stands for `thread`. A part may have four at a time. All parts' threads together take one thread's turns from the loop (nested thread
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
| A deadline of 100 ms on an endless call, alone and beside those 17 threads | ended after 100.1 and 100.2 | ended after 100.1 |

With a minor collection of 0.8 ms first, thirty parts took 33 to 35 ms in a new process before grants; this was not measured again.

The collection is owed from loading the kernel: plain allocation in its place sets off the same one. Whoever loads the shipped parts at the start should ask for a
minor collection first. It is not known whether the large one is then avoided or only comes later.

### 9.5 Doors to what is outside

`private/doors.rkt`, for a part. Each takes the grant first, and whoever has the value may use it: a command that writes a file declares an argument of the type
`file-to-write-type` and is handed the file. There is no door that takes a path.

| Door | Grant | |
|---|---|---|
| `(file-read g)`, `(file-facts g)` | `(file <path> read)` or `read-write` | Bytes; size and time of change, or `#f` when there is no file. A file larger than half the part's memory is refused |
| `(file-write! g bytes)` | `(file <path> read-write)` | Beside it and renamed; keeps the permissions |
| `(folder-list g)`, `(folder-make! g)` | `(folder <path> ...)` | Names, each `'file` or `'folder`; makes the folder |
| `(folder-file g name [mode])`, `(folder-subfolder g name [mode])` | `(folder <path> ...)` | A narrower grant, for one file or folder in it |
| `(network-connect g #:tls? #t)` | `(network <host> <port>)` | Two ports. The host has to prove its name, unless `#:tls? #f`. At most 30 s |
| `(program-run g arguments #:input #:in #:within-ms)` | `(program <path>)` | Exit code, output, errors. No shell. Ended after 60 s unless told otherwise |
| `(environment-read g)` | `(environment <name>)` | A string or `#f` |
| `(clipboard-text g)` | `(clipboard-read)` | A string or `#f`. At most 5 s |
| `(open-with-system g what)` | `(open-with-system)` | An http, https or mailto link, or a file's grant |

- **A path** in a request is complete, or starts with `~/`. Links are followed, and files are compared by their identity on the disk and not by name, so neither a link nor
  another spelling leads out of a folder (`private/places.rkt`). Between the check and the opening another program could still change a link; that is accepted (TRUST.md §9.5).
- **Never given**, whatever was approved: the folder of the kernel's file, the shipped parts, the kept forms, the kernel, Racket's libraries, and what the program adds with `#:never`.
- **`network-connect`, `program-run` and `clipboard-text` are refused inside a call.** A part uses them in `start-work`, and has the loop run a command with the result (`ask-for-command`).
- **The work is the kernel's**, outside the part's guard. Each grant has a custodian below the part's, and what a door opens is under it. So it is closed when the grant is taken back or the part ends.
- **The two ports of `network-connect` are the one thing that is handed to a part and can change.** The rule that only unchangeable data crosses (§9.2) does not hold for them.
- **The kernel has no window.** The clipboard and opening go through entries of the kind `host-door`, which only the kernel's side can add: `clipboard-text`, `open-url`, `open-file`.
  `rackmac-shell/host.rkt` adds them from Rally's public names. Without them the door is refused.
- **A command's argument** that is a file or a folder has one of the types `file-to-read-type`, `file-to-write-type`, `folder-to-read-type` and `folder-to-write-type`. Whoever fills it in makes the grant
  with `make-grant`. A grant has no written form, so a command that was given one cannot be recorded yet.

### 9.6 Approvals, the start and safe mode

| Binding | Contract | |
|---|---|---|
| `set-kernel-home!` | `#:file #:shipped #:kept-in #:never #:safe?` | S: once, before any part is loaded: the kernel's file, the folder of the shipped parts, that of the kept forms, what is never given, and safe mode |
| `load-parts!` | `(->* ((listof path-string?)) (#:person ... #:installed ...) (values (listof part?) (listof question?)))` | S: the shipped parts in the order given, then the others that are approved. Gives a question for each that is not |
| `part-question` | `(-> path-string? (or/c #f question?))` | S: `#f` when this content is approved |
| `question-part`, `-path`, `-hash`, `-requests`, `-before` | | S: `before` has the requests that were approved for other content of that part, so a prompt can show what is new |
| `request-words` | `(-> request? string?)` | S: what saying yes allows, in plain words |
| `answer-question!` | `(-> question? (listof request?) approval?)` | S: writes the approval. Only what the part asks for can be approved |
| `approvals-now`, `withdraw-approval!` | | S: for the list of parts |
| `keep-provider!`, `forget-provider!` | `(-> symbol? void?)` | S: the person accepts the provider that is on trial, and then it is written; or goes back to the shipped one at the next start |
| `safe-mode?` | `(-> boolean?)` | S |

- **A provider on trial is never written:** `keep-provider!` ends the trial first, and nothing else writes one.
- **A part that asks for nothing is asked about too**, since a file that another program put there must not run.
- **An approval is for the next load.** A loaded part is not given more.
- **Shipped** is what lies in the folder that was said, whatever `#:from` says. Its manifest is its approval. For a service with a cell it is also the part that is brought when nobody provides it (`ship-provider!`).
- **In safe mode** the loader refuses every other part, and the start does not look at approvals or chosen providers. Withdrawing an approval and going back to a shipped provider still work, as they are ways out.
- One part that fails is reported (`'load-failed`) and stops no other.

### 9.7 A part and the window

The kernel has no window. `window.rkt` is for the program that has one; [ELEMENTS.md](ELEMENTS.md) says what Rackmac does with it. No part may call any of it but through a library.

| Binding | Contract | |
|---|---|---|
| `offer-library!` | `(->* (symbol? path? namespace? #:identity string?) (#:needs (or/c #f known-request?)) void?)` | The program's own copy of a module, for parts to require by that name. The names a part can write are in `part/language.rkt` |
| `hand-over` | `(-> any/c (-> procedure? any/c) any/c)` | A value as the running part gives it to the window: every procedure in it runs in place as that part. The second argument tells procedures that stay as they are |
| `call-window` | `(-> (-> any) any)` | For the running part: the window's own work, with the kernel's settings, on the same thread |
| `call-view` | `(-> procedure? any)` | For the program: makes a part's view, with the time that loading has |

- **In place.** A window takes changes on its own thread alone. So such a procedure runs on the thread that calls it, with the part's guard, inspector, environment, grants and custodian
  put over the ones that hold there. What the caller keeps in parameters of its own goes on.
- **Nothing can end such a call,** and what it allocates is not charged to the part. One that took longer than a callback may is reported when it returns; the third within a minute turns the part off.
- **All of it needs the grant `(view elements)`.** What a view starts is under that grant's custodian, and ends with it.
- **A library** goes only to a part whose source names it and which holds what the library needs. Its identity is in the key of the part's kept form.
- **A part with `(full)`** may be written in any `#lang` (`private/part.rkt`, "a part in ordinary Racket"). It has Racket's modules, Rackmac's own guard and environment, and
  the kernel's names for parts as `'rackmac/kernel`. Deadlines, the memory limit and the grants for doors hold as before. It runs from the source that was approved and is not kept compiled.

## 10. Time (`time.rkt`)

### 10.1 The command loop

The kernel runs one loop thread. Every invocation is queued to it, and every commit happens on it.

```racket
(struct run (id invocation owner started repeatable?) #:transparent)
```

The loop runs from the moment the package is instantiated: loading an extension already commits (its settings, its
messages), so there is no time when a commit has nowhere to go.

For each invocation, in order of arrival:

1. Resolve the command in the context's scope chain at call time (late binding: a command replaced a moment ago is
   the new one). Unknown: report and drop.
2. Check `#:applies`.
3. Arguments are already filled (§7.3); if the invocation came complete, nothing is asked.
4. Fire the `before-command` hook, as the kernel.
5. Run the body (with its wraps) as the command's owner (§9.2), with `current-run` bound, under its budget.
6. Commit the returned transactions (one all-or-nothing commit for the list), joined to any the body committed
   mid-run. One undo step per root changed.
7. Fire `after-command`, append the run to the run log, and queue a follow-up invocation if the body returned one.

| Binding | Contract | Tier |
|---|---|---|
| `start-kernel!` | `(-> void?)` | S: everything is loaded: runs the hook `kernel-started` once and starts computing derived values; idempotent |
| `current-run-id` | `(-> (or/c #f exact-nonnegative-integer?))` | E |
| `run?` and accessors | | E |
| `recent-runs` | `(-> exact-nonnegative-integer? (listof run?))` | S: for recording and Repeat |
| `last-run` | `(-> (or/c #f run?))` | S: the palette itself is never last; the command chosen in it is |

The loop never waits on a person (§7.3) and never waits on a worker (§10.3). Rally's UI thread sends invocations and
reads the store; it never commits. Racket threads in one place are preemptive, so a worker thread cannot freeze the
loop, but it does share the CPU; heavy work goes to a place (§10.3).

### 10.2 Budgets and limits

| Budget | Default | On overrun |
|---|---|---|
| A command body (the shell's or the kernel's) | not timed | Stop ends it |
| A part's callback (listener, filter, hook, provider) | 100 ms, from its limits | its thread is ended, and it is reported |
| A part's command body | 50 ms soft, 2 s hard | soft: reported as slow, and the run finishes; hard: ended as by Stop |
| A listener, filter, hook entry, applies predicate, region provider | 2 ms soft | reported; after three overruns in a minute the reporter offers to turn the owner off (#614) |
| A part's memory | 256 MiB, from its limits | custodian limit: the part is ended, turned off and reported |

The budgets are settings (`kernel.budget.*`), read through `setting-ref` at `everywhere`, so a person may change them
and an extension may not (settings at `everywhere` with person rank win). These limits hold a
part. How long a keystroke takes has none: it is measured by hand (`bench/keystroke.rkt`, `rackmac-parts/bench/key.rkt`)
and compared with the results before ([REDESIGN.md](REDESIGN.md) §3.6; DECISIONS.md, entry 24).

### 10.3 Stop

Stop is a person's act to get control back. It always works.

| Binding | Contract | Tier |
|---|---|---|
| `stop!` | `(-> void?)` | S: the host's input path calls it before the key service sees the key, never through the queue |
| `stopped`, `stopped?` | the value a stopped run returns | E |

- **What it stops:** the running command, every task that run started, and every thread a part started in it with `start-work`. Queued invocations
  are kept.
- **How:** the shell's and the kernel's own code runs on the loop thread, so Stop breaks the loop thread (`break-thread`); the loop's
  per-run handler catches the break. If the run has not ended after 250 ms (breaks disabled), the kernel kills the
  loop thread and starts a fresh one. That is safe because all state is in the store's immutable value and the
  registry's: the old thread holds nothing that the new one needs. A part's code runs on a thread of its own, which
  is ended at once, since a part can catch a break. That is no failure of the part's: it gets no strike and stays loaded.
- **Nothing lands late.** Code that the killed thread had called may run on for a moment. Before anything is put back, the store's value is replaced by a fresh
  copy (`kstate-fence!`), so whoever read it before loses the swap; and `commit!` refuses when the thread its call began on is gone. The cells of the services have the same
  (`cell-fence!`), and the documents service is asked to take back what the run changed there (REDESIGN.md §3.12).
- The 250 ms, and when derived values are due, are measured on the clock that setting the computer's time does not move.
- **Rollback:** transactions the run committed mid-run are taken back by committing their inverses, newest first
  (label "Stop"), and each root gets back the history it had before the run, so neither Undo nor Redo knows of it. A
  run whose body raises is rolled back the same way. Returned transactions were never committed. The document is never
  left half-changed. The run is not recorded and leaves no undo step.
- The reporter says what was stopped, and its owner.

### 10.4 Tasks and derived values

Work that is not typing runs as a task: it reads a snapshot, computes on another thread or place, and commits only if
the document has not moved on.

| Binding | Contract | Tier |
|---|---|---|
| `spawn-task` | `(->* ((-> workspace? any)) (#:name symbol?) task?)` | E |
| `place-apply` | `(-> (or/c module-path? path?) symbol? place-message-allowed? any/c)` | E: runs a module's function in a place of the pool and waits; from a task. Refused to a part, which has no limits in a place |
| `task-commit!` | `(-> (or/c transaction? (listof transaction?)) (or/c 'committed 'stale 'gone))` | E: from a task; sent to the loop, waits for its answer |
| `task-cancel!`, `task-done-evt`, `task?` | | E |
| `schedule-after` | `(-> exact-nonnegative-integer? (-> any) task?)` | E: a timer owned by the caller |
| `define-derived` | syntax over `register!` with kind `derived` | E |

```racket
(define-derived word-count
  #:kind 'text
  #:compute (lambda (v) (count-words (text-value-string v)))   ; runs off the loop, on a snapshot
  #:field 'word-count                                          ; stored in text-value-fields
  #:debounce 150)                                              ; ms after the last change
```

- **A task of the kernel's or the shell's runs on a parallel thread** (Racket 9's `#:pool 'own`); a part's runs on an ordinary one (§9.3, #935). With ordinary threads, which take turns, a busy
  background computation put the keystroke's 99th percentile at 1.0 ms; on parallel ones it is 0.2 ms.
- **A task loads no module.** What it uses is required by the extension's modules, so that it is there before any task
  runs; a `lazy-require` or `dynamic-require` in a task is reported by name (§9.3, #923). The report sees a module being
  loaded, not one that was declared and is only instantiated then. Work in a place is free of this: a place has modules
  of its own.
- A derived value of a text kind lives in a field, so the kinds are `text` and its descendants. When its owner is
  unloaded the field is removed from every document.

- A task runs as its owner. A thread of the kernel's watches it, and ends it when it is cancelled, when Stop ends its run and when its owner is unloaded.
- `task-commit!` checks `base` as `commit!` does; with a kind that rebases (text does), a word count computed before
  three keystrokes still lands, mapped. Otherwise it is `'stale` and the scheduler runs the derived value again on
  the new snapshot.
- A derived value's commit is `undoable? #f` and is never a step.
- `#:compute (list module-path 'function)` runs the computation in a place from a pool the kernel owns (one per core,
  at most a setting); a place cannot be given a closure. The input is the value converted with the kind's
  `place-message` form, which a kind supplies only if it wants place work. Markdown parsing, the Library index and
  spelling share this pool (#616). The pool's places belong to the kernel's custodian, not their first caller's
  (#866).
- Synchronous derived fields, those that must be current on the same keystroke (the structure tree for the caret's
  region), are the text kind's own fields, updated inside `change-apply`, and count against the keystroke gate.

## 11. Invariants, each with its test

| Invariant | Test |
|---|---|
| The kernel has no GUI and requires nothing of Rackmac or Rally | layering test over the package (#878) |
| Every export is contracted and has a running example | export test over each module (#878) |
| Only three boxes are mutable | the expanded-code scan of §2.3 |
| `apply-transaction` then its inverse gives an `equal?` workspace | rackcheck, over random changes of every registered kind |
| Undo after any run returns each changed root to its value before the run | rackcheck over random command sequences |
| `change-rebase` agrees with applying in the other order, for kinds that rebase | rackcheck, text kind |
| Load then unload leaves an `equal?` registry | one case per built-in, and random registrations |
| Every kind presents as text | one test over the registry's document kinds' examples |
| Resolution is independent of load order | rackcheck: shuffle registration order, same `resolve` answers |
| A cancelled run changes nothing and records nothing | unit |
| Stop rolls back a run that committed mid-run, even with breaks disabled | unit, with a body that loops in `parameterize-break #f` |
| A stale task commit never lands; a rebased one lands mapped | unit |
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
| Stepping out costs nothing at idle (< 1 µs per event) | dissolved: no dispatcher wrapper; the keystroke gate (§10.2) covers the path |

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
| One extension never requires another; what two share goes in a public library | TRUST.md's loader, and the layering test |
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
| Hot readers may be bare, each named with its measured reason (contracts cost +11 to +25 % there) | §2 rule 1; `text-value-length`, `text-value-ref` |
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
contracts are the exact ones.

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
