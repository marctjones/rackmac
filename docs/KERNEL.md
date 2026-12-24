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
| `TRUST.md` and `SECURITY.md` | the four layers' policy, the manifest, consent and content pinning, the capability broker and the kinds of capability, `#lang rackmac/extension`, Run Selection, places for hostile code | the policy that `owner.rkt` enforces |
| `SERVICES.md` | the catalogue of replaceable services, one contract each | the three services the kernel calls (§7.6) |
| `DATA-IDIOMS.md` | which Racket data structure for what | the conventions of §2 |

## 0. How to read the binding tables

Each binding has a **tier**:

- **E**: the extension API. `rackmac/api` re-exports it, and a confined extension may use it.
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
  owner.rkt           ; 6  Layers of trust: owners, unloading, limits, exceptions, capability?
  loader.rkt          ; 6  loading a part in its compartment (§9.4), and, until grants replace the layers, a unit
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
repository). **It never requires** the rest of Rally, `racket/gui`, `racket/draw`, `racket/class`,
`ffi/unsafe`, or any `rackmac` module. A layering test over every module of the package holds this (#878).

**Module order.** A public module requires only modules of `private/`, and only `main.rkt` requires a public one. The
modules of `private/` are in one order, listed in `tests/layering-test.rkt`, and each requires only modules before it:
presentable, value, transaction, registry, resolve, invoker, compartment, part, register, kinds, presentation type, store,
hook, command, loop, task, loader. Only `part` requires anything of `part/`, whose language requires `compartment`. A new module takes a place in that list.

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
   `exn:fail:kernel:unknown` (no such entry), `exn:fail:kernel:refused` (a filter or the trust layer refused),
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

**A confined owner's authority.** Its commits are refused unless every transaction is on the document its run was
given, or is a `message-change` whose message is its own (TRUST.md).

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
  workspace and returns a transaction. A filter registered by a confined owner may only refuse, never rewrite
  (`TRUST.md`).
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
   capabilities  ; (listof capability?): what the command's owner was handed (TRUST.md)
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

- **`source` cannot be claimed.** A context made by code that is neither the kernel nor a service gets `'script`,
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
- `capabilities` are the only authority a confined command has (TRUST.md). A trusted one has them too, and may also
  use internals.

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
| `service-slot?`, `provider?` and accessors | `struct-out` | E |

- The provider's operations are owned procedures (§9.2). When one raises, breaks the slot's contract or misses its
  deadline, the invoker records a **strike** against the provider and answers that call from the default provider.
  After three strikes in a minute the slot uses the default for the rest of the session, and the reporter says so.
- A provider is chosen per invocation, when the context is made: a swap takes effect between commands, never inside
  one.

#### 7.6.2 The write primitive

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

## 9. Layers of trust (`owner.rkt`)

The policy is `TRUST.md`'s. This module is the mechanism every other module goes through.

### 9.1 Owners

```racket
(struct owner
  (id            ; symbol?: 'kernel, 'person, 'markdown, 'ext:matters ...
   layer         ; (or/c 'kernel 'service 'trusted 'confined)
   source        ; (or/c #f path? module-path?)
   custodian     ; custodian?
   limits)       ; limits?: memory (bytes) and time budgets (§10.2)
  #:authentic)
;; An owner is loaded while an entry of kind 'owner names it. Its registrations are the registry's entries whose
;; owner field is it; undo actions that are not entries (a file it created, say) are entries of kind 'undo-action.
```

| Binding | Contract | Tier |
|---|---|---|
| `owner?`, `owner-id`, `owner-layer`, `owner-source` | | E |
| `current-owner` | `(-> owner?)` | E: read-only; there is no exported parameter to set it |
| `owner-rank` | `(-> owner? exact-nonnegative-integer?)` | E: person 3 > trusted 2 > service 1 > built-in or kernel 0 |
| `person-owner` | `owner?` | S |
| `limits?`, `default-limits` | memory in bytes, and milliseconds for a callback, a command and a load | S |
| `turned-off?` | `(-> symbol? boolean?)` | S: the reporter or the memory limit turned this owner off |
| `make-owner` | `(-> symbol? (or/c 'service 'trusted 'confined) (or/c #f path? module-path?) limits? owner?)` | K: the loader only |
| `capability?` | `(-> any/c boolean?)` | E: an opaque, `#:authentic` struct; only the broker (TRUST.md) makes one, and it is not a place message |

The kernel guarantees TRUST.md's properties:

1. **The loader sets the owner.** No public binding takes an owner from extension code, `current-owner` is exported
   as a reader only, and a confined owner cannot make an owner.
2. **Every procedure in the registry is owned**, and one invoker calls it.
3. **A confined owner's code runs on its own thread** under its custodian, which has a memory limit; the caller waits
   with a deadline; Stop or the deadline ends it with `kill-thread`, so disabling breaks cannot stop it. Trusted
   owners run on the calling thread. What confined code calls that is not its own (an entry of a trusted owner) runs on
   the thread that waits for it, as that owner, so confined limits never end trusted work half-way.
4. **`capability?` cannot be forged**: its constructor is not exported, and it cannot cross a place channel.
5. **Every transaction records its origin** (§4.2).
6. **Unloading is the kernel's, a service's, or the owner's own act.** One extension cannot unload another.

### 9.2 The one invoker

```racket
(struct owned (owner proc) #:authentic
  #:property prop:procedure
  (lambda (self . args) (call-as-owner (owned-owner self) (lambda () (apply (owned-proc self) args)))))
```

| Binding | Contract | Tier |
|---|---|---|
| `call-as-owner` | `(-> owner? (-> any) any)` | K |
| `owned?` | `(-> any/c boolean?)` | E |

`call-as-owner` parameterizes `current-owner`, installs the owner's custodian as `current-custodian`, starts the
budget clock (§10.2), and catches `exn:fail`, which it reports with the owner's name and re-raises as
`exn:fail:kernel` to the caller (a listener's failure is skipped by its caller; a command's ends its run). It is the
only place an owner's code is entered: command bodies, applies predicates, listeners, filters, hooks, wraps, region
providers, derived computations, scheduled timers, and, through Rally's guarded invoker (rally #117), every UI
callback an extension gave. Work an owner starts later (a thread, a timer) runs as that owner because it was started
inside `call-as-owner`, so its registrations are recorded and its threads die with its custodian. That closes
EXT-LOADER's two gaps (§12.4).

### 9.3 Load and unload

| Binding | Contract | Tier |
|---|---|---|
| `load-owner!` | `(-> owner? (-> any) (or/c 'loaded (list/c 'failed string?)))` | K: runs the thunk (the module's instantiation) as the owner |
| `unload-owner!` | `(-> owner? void?)` | S: idempotent |
| `loaded-owners` | `(-> (listof owner?))` | S |
| `owner-entries` | `(-> owner? (listof entry?))` | E: one's own; another owner's only from trusted code |

Unload, in order:

1. Every `undo-action` entry of the owner runs, newest first; an undo that raises is reported with the owner's name,
   not swallowed, and the rest still run. Then every entry whose owner is it is removed from the registry in one
   update.
2. Entries of kinds the owner defined, whoever registered them, are removed, and their owners are told.
3. `custodian-shutdown-all` on the owner's custodian: its threads stop, its ports close, its timers (kernel timers,
   §10.3) stop.
4. Its `owner` entry is removed, so it is no longer loaded; a second call does nothing.

**The check:** after loading an owner and unloading it, `(equal? (current-registry) before)` holds (ARCHITECTURE.md
§7). One test per built-in extension.

What the loader reads first (the manifest), in which order owners load (essential first, then priority, then name),
what a failed built-in shows the person, folder extensions, and the rule that one extension never requires another
are `TRUST.md`'s loader section, carrying EXT-LOADER's settled points (§12.4). The kernel guarantees that nothing of
an extension runs before its owner and limits exist (#887).

**Loading a unit** (`loader.rkt`).

| Binding | Contract | Tier |
|---|---|---|
| `read-manifest` | `(-> path-string? manifest?)` | S: `extension.rktd`, as data; raises `exn:fail:rackmac:manifest`, naming the field |
| `load-unit!` | `(->* (path-string?) (#:layer (or/c 'service 'trusted 'confined) #:limits limits? #:id (or/c #f symbol?)) (values owner? (or/c 'loaded (list/c 'failed string?))))` | S: only the kernel and services may call it |

- The unit is read, expanded, compiled and run as its owner, from source, in a module registry of its own with the
  kernel's modules attached, so loading it twice gives a fresh instance and a reader or macro of its own runs under
  its limits (#887). A load that fails or is stopped is unloaded whole.
- **Modules two threads share are loaded by one of them, before the other needs them** (#923). Racket does not guard a
  module's instantiation: a second thread sees it half made, and a thread killed meanwhile leaves it so for good. Units
  are safe from each other, each with a module registry of its own. The kernel, which they share, is made whole by a
  thread of the kernel's that nobody can stop, before a unit is attached to it. A unit requires what its tasks use
  (§10.4); a program requires `rackmac-kernel` before it starts threads of its own.
- While a confined unit loads it may read its own folder and Racket's own collections, and nothing else: it may not
  write, open a connection, start a program or load native code. The kernel's public modules are attached, so it reads no
  file of the kernel's. A link that leads
  out of its folder is refused. Libraries that come as packages wait for TRUST.md §11's allow-list (Core 4).

### 9.4 Parts and compartments

The design is [REDESIGN.md](REDESIGN.md) §3.3 and §3.5. This is what is built (2026-12-24); grants, Stop, names and
replacing are not, so a part is given an empty hash of grants and nothing of the shell is a part yet.

| Binding | Contract | Tier |
|---|---|---|
| `load-part!` | `(->* (path-string?) (#:limits limits? #:kept-in (or/c #f path-string?)) part?)` | S: only the kernel and services may call it |
| `part-started` | `(-> part? any/c)` | S: what the part's `start` returned |
| `call-part` | `(->* (part? procedure?) (#:deadline-ms (or/c #f (and/c real? positive?))) #:rest list? any)` | S: calls a procedure of the part's, as the part |
| `part-declaration`, `part-hash`, `part-owner`, `part-ended?` | from `part?` | S: the hash is of the manifest and all modules, SHA-256 in lower-case hex, for the approvals |
| `end-part!` | `(-> part? void?)` | S |
| `call-in-compartment`, `call-on-account` | `private/compartment.rkt` | K: as the part, behind its guard; and the kernel's own work on the part's account |

- **`private/part.rkt`** reads a part as data, compiles it and keeps it. A part is a folder with `part.rktd`, or one module, which needs no
  manifest. Its modules are the `.rkt` files in the folder itself, and one requires another by its file name.
- **`private/compartment.rkt`** is what it runs in. A failure, a missed deadline and the memory limit are reported and counted as a confined owner's are
  (§9.2): the third missed deadline, or the memory limit, turns the part off.
- **Reading and compiling have the deadline and the memory limit too**, though not the guard. A part has no phase-1 code, but a `define-syntax-rule`
  that expands to itself never ends, and neither does reading a number of a hundred million digits.
- **A kept form** is trusted like the kernel's own code. It is good only for the same source, the same build of the language, the same Racket and the same
  place on disk. Whoever loads parts gives a folder that no part can write.
- **The guard** answers one question: whether something exists in the folders of Racket's own libraries, or what the current folder is, which Racket asks when a part's
  modules start.
- **Threads.** `start-work` stands for `thread`. A part may have four at a time. All parts' threads together take one thread's turns from the loop (nested thread
  groups), and each may use a quarter of the processor's time, after which it is suspended for a while. So a door that a part may
  call from such a thread must not hold a lock while it runs.
- **What a part returns is not wrapped.** A procedure among it runs as whoever calls it unless it is called with `call-part`.

`bench/parts.rkt` measures it, by hand. Racket 9.3 on this Mac, 2026-12-24:

| | ms |
|---|---|
| Thirty parts of 200 lines from kept forms, files read and hashed, **in a new process, as at a start** | **65 to 67 (allowed: 50)**, 34 or 35 of them one collection of memory |
| The same after a minor collection of 0.8 ms, which is counted | 33 to 35 (by a scratch program, three runs) |
| The same in a process that has loaded them before | 29 to 30 |
| The same from source, compiled and kept | 2,200 |
| A call into a part, median and 99% | 0.005 and 0.014 |
| The same beside one thread that never rests | 0.005 and 0.081 |
| The same beside 17 such threads of five parts | 0.079 and 0.098 |
| A deadline of 100 ms on an endless call, alone and beside those 17 threads | ended after 100.1 and 100.2 |
| What this adds to loading the kernel | 6, on 108 |

The collection is owed from loading the kernel: plain allocation in its place sets off the same one. Whoever loads the shipped parts at the start should ask for a
minor collection first. It is not known whether the large one is then avoided or only comes later.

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
| A command body (trusted) | 50 ms soft | reported as slow, naming the owner and command; the run finishes |
| A confined callback (listener, filter, hook, provider) | TRUST.md's deadline (100 ms) | killed with `kill-thread`, reported |
| A command body (confined) | 50 ms soft, 2 s hard | hard: killed as by Stop |
| A listener, filter, hook entry, applies predicate, region provider | 2 ms soft | reported; after three overruns in a minute the reporter offers to turn the owner off (#614) |
| A confined owner's memory | TRUST.md's limit (256 MiB unless the manifest asks less) | custodian limit: the owner is unloaded and reported |
| The kernel's share of a keystroke: invocation received to listeners done, one character typed in a 100 KB note | 1 ms at the 99th percentile on the reference Mac | the stage 1 gate fails |

The budgets are settings (`kernel.budget.*`), read through `setting-ref` at `everywhere`, so a person may change them
and an extension may not (settings at `everywhere` with person rank win). The keystroke gate is a kernel benchmark run
in every quick check; the whole 16 ms key-to-screen gate is the shell's benchmark (stage 2). A 5 MB file is
best-effort and never fails a gate (owner, 2026-12-21).

### 10.3 Stop

Stop is a person's act to get control back. It always works.

| Binding | Contract | Tier |
|---|---|---|
| `stop!` | `(-> void?)` | S: the host's input path calls it before the key service sees the key, never through the queue |
| `stopped`, `stopped?` | the value a stopped run returns | E |

- **What it stops:** the running command, and every task that run started. Queued invocations are kept.
- **How:** a trusted body runs on the loop thread, so Stop breaks the loop thread (`break-thread`); the loop's
  per-run handler catches the break. If the run has not ended after 250 ms (breaks disabled), the kernel kills the
  loop thread and starts a fresh one. That is safe because all state is in the store's immutable value and the
  registry's: the old thread holds nothing that the new one needs. A confined body runs on its own thread and is
  killed at once.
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
| `place-apply` | `(-> (or/c module-path? path?) symbol? place-message-allowed? any/c)` | E: runs a module's function in a place of the pool and waits; from a task. Refused to confined code, which has no limits in a place |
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

- **A task runs on a parallel thread** (Racket 9's `#:pool 'own`). With ordinary threads, which take turns, a busy
  background computation put the keystroke's 99th percentile at 1.0 ms; on parallel ones it is 0.2 ms.
- **A task loads no module.** What it uses is required by the extension's modules, so that it is there before any task
  runs; a `lazy-require` or `dynamic-require` in a task is reported by name (§9.3, #923). The report sees a module being
  loaded, not one that was declared and is only instantiated then. Work in a place is free of this: a place has modules
  of its own.
- A derived value of a text kind lives in a field, so the kinds are `text` and its descendants. When its owner is
  unloaded the field is removed from every document.

- A task runs as its owner, under its custodian, so unloading the owner stops it, and Stop stops a run's tasks.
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
| A confined body over its hard budget is killed | unit |
| The kernel's keystroke share is within budget | benchmark, every quick check |
| Confined code cannot obtain an owner, a capability or `commit!` authority it was not handed | the bypass tests of #851 to #856, rewritten against the kernel (TRUST.md) |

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
| A namespace per extension is too slow at launch (5-6 ms each); built-ins share one | TRUST.md's loader; the launch budget (50 ms for the built-ins, 2026-12-19) stays |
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

**Not built in Core 1:** `write-file-atomically` (§7.6.2, #865), and the services themselves (Core 2). The kernel calls
the asker, the reporter and the clock through their slots, and with none registered it asks nobody, keeps the reports
(`recent-reports`) and uses the system's clock.

**Known gaps, for TRUST.md's stage (Core 4):** the methods of a confined extension's own structs are not entered through
the invoker, so they run as their caller and without limits (#918); confined code can read every open document (#919).
