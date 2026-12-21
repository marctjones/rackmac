# Data idioms

_Status: specification for the new kernel, stage Core 0 (#876). It details §3 of [ARCHITECTURE.md](ARCHITECTURE.md)
and binds every module of `rackmac-kernel`, `rackmac-services`, the shell, the format libraries and every extension
written against the new API. The frozen old core is not rewritten to it; code ported out of the old core is.
Binding names in the examples (`note`, `registry-add!`, `present-text`) are illustrative: `KERNEL.md` and
`PRESENTATIONS.md` own the real ones. Every example was run on Racket 9.3._

The kernel's idea is "everything is a typed immutable value that can always be presented as text, and changes only
through transactions" (ARCHITECTURE.md §1). This page says which Racket data structure carries which kind of value,
how to contract it, where mutation is allowed, and how each rule is checked.

## 1. Which structure for what

| Need | Use | Not |
|------|-----|-----|
| A record with named fields (a note, a command, a transaction, a pane) | an immutable `struct`, `#:transparent`, contracted at `provide` (§2) | a hash with fixed keys; a class; `#:mutable` |
| A record whose identity is a secret (a capability, a host handle) | an opaque immutable `struct`, constructor not exported (§2.4) | a transparent struct anyone can build |
| An open map: keys not known when the code is written (settings, attributes, the registry's tables) | an immutable `hasheq` (symbol keys) or `hash` (`equal?` keys) (§3) | `make-hash`; an association list over ~10 entries |
| A sequence used whole, built at the front, taken apart with `match` | a list (§4.1) | a treelist "just in case" |
| An indexed or growing sequence (rows, tabs, lines of a result, a picker's candidates) | `racket/treelist` (§4.2) | `list-ref` in a loop; a vector in a value |
| Text of a document | the rope and its `changes` from the text package (§5) | a `string` for anything that is edited |
| Membership | an immutable `seteq` or `set` from `racket/set` (§6) | a hash to `#t`; `memq` over a long list |
| A protocol several structs implement | `racket/generic` (§7) | `racket/class`; a struct field holding a dispatch table |
| Ambient context (the logger, the clock, a budget, a test knob) | a parameter (§8) | a module-level variable with `set!`; a parameter for "the current document" |
| Everything extensible (commands, kinds, keys, settings, services, hooks) | one entry in the one registry (§9) | a module-level hash; a `set-...!` setter |
| A data file or a manifest | plain S-expressions, read with a locked-down `read`, decoded by a contract (§10) | `eval`, `load`, `#lang` data files; prefab structs on disk |

The rest of this page is one section per row, each with when to use it, the rules, an example from the kernel, and
the check (collected in §12).

## 2. Records: immutable contracted structs

**When.** Any value with a fixed set of named fields. This is the default; a hash is only for keys that are not
known in advance.

**Rules.**

1. No `#:mutable`, on the struct or a field. An update is `struct-copy`, which returns a new value.
2. `#:transparent` for values: `equal?` compares fields, the printer shows them, `match` destructures them, and two
   versions of a document can be compared in a test. Omit it only for §2.4.
3. Field contracts go on the provide: `(contract-out (struct note ([path path-string?] ...)))`. They also check
   `struct-copy` from outside the module.
4. An invariant across fields (`from <= to`) goes in `#:guard`, which runs on every construction, `struct-copy`
   inside the module included.
5. Each exported value kind has a named contract `kind/c` beside its predicate, for use in other contracts.
6. A field holds a value, never a procedure that reaches state. A procedure-valued field is allowed for commands and
   hooks, whose contract is an arrow contract, and they live in the registry (§9).
7. `#:prefab` only for messages between places. Not on disk (§10).

**Example: a span, with a cross-field guard.**

```racket
#lang racket/base
(require racket/contract)
(provide (contract-out
          (struct span ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?]))
          [span-length (-> span? exact-nonnegative-integer?)]))

(struct span (from to) #:transparent
  #:guard (λ (from to name)
            (unless (<= from to) (raise-arguments-error name "from must not exceed to" "from" from "to" to))
            (values from to)))
(define (span-length s) (- (span-to s) (span-from s)))

(module+ test
  (require rackunit)
  (check-equal? (struct-copy span (span 2 5) [to 9]) (span 2 9))
  (check-exn exn:fail? (λ () (span 5 2))))
```

**Example: updating a value.** `(struct-copy note n [title "Plan v2"])` returns a new note; `n` is unchanged, so a
worker holding `n` as a snapshot needs no lock.

### 2.1 Equality and hashing

Transparent immutable structs, immutable hashes, lists, treelists, sets and ropes compare with `equal?`. Use `eq?`
only on symbols, keywords and opaque handles. Do not add `gen:equal+hash` unless a kind's equality differs from its
fields (a rope compares by content, not by tree shape); then write the property test that `equal?` values have equal
`equal-hash-code`.

### 2.2 Variants

A closed set of variants (the kinds of a change, the results of a command) is one struct per variant under a shared
parent or a shared contract `(or/c insert? delete? replace?)`, taken apart with `match`. Not a `kind` symbol field
with a `case` on it.

### 2.3 Size and speed

A struct with ten fields costs one allocation per `struct-copy`; that is cheaper than the hash it replaces. A value
with many independently changing parts (the workspace) is a struct of smaller structs, so an update copies only the
path to the change.

### 2.4 Opaque structs for capabilities and handles

A capability (TRUST.md) and a host handle (a window id from Rally) must not be forged or inspected by code that was
not handed one. They are opaque (no `#:transparent`), immutable, and the module exports the predicate and the
accessors it means to, never the constructor. `equal?` on them is `eq?`, which is what a capability needs.

## 3. Open maps: immutable hashes

**When.** Keys that are data, not code: settings by name, a document's attributes, the registry's tables, an index.

**Rules.**

1. `hasheq` when the keys are symbols or keywords; `hash` when they are strings, paths or structs.
2. Update with `hash-set`, `hash-update`, `hash-remove`; they return a new hash and share the rest.
3. Contract with `(hash/c key/c value/c #:immutable #t)`, never a bare `hash?`.
4. `hash-ref` without a default raises; give a default only where a missing key is normal, not to hide an error.
5. A mutable hash (`make-hash`, `make-hasheq`, `make-weak-hash`) is allowed only inside one function call, as an
   accumulator that never escapes, or as a cache under §9.3. Never at module level.

**Example: settings as a value.**

```racket
(define defaults (hasheq 'tab-width 4 'wrap #t))
(define mine (hash-set defaults 'tab-width 2))   ; defaults unchanged
(hash-update mine 'tab-width add1)                ; => (hasheq 'tab-width 3 'wrap #t)
```

How a setting is looked up across document, mode, folder and global scope is the scope resolver's job (KERNEL.md,
#882); each scope's table is one of these hashes.

## 4. Sequences

### 4.1 Lists

**When.** The sequence is built front to back or consumed whole: a command's arguments, the items of a menu, the
entries an owner registered, the results of a `for/list`.

**Rules.** Traverse with `for` forms and destructure with `match`; no hand-written recursion with an accumulator
where `for/fold` says it. No `list-ref` or `length` inside a loop, which makes it quadratic: that is the sign the
sequence wanted to be a treelist.

### 4.2 Treelists

`racket/treelist` is Racket's persistent vector: `treelist-ref`, `treelist-set`, `treelist-add` (at the end),
`treelist-insert`, `treelist-delete`, `treelist-take`, `treelist-drop` and `treelist-append` are all O(log n), and
an update shares everything it does not change.

**When.** Access by index, growth at the end, or a length asked often: the rows of a table, the tabs of a pane,
the candidates of a picker, the lines of a search result.

**Rules.** Build with `for/treelist`, traverse with `in-treelist`. Racket 9.3 has no `treelist/c`: contract a
treelist field with `treelist?` at the boundary, and check the elements where they enter (the constructor of the kind
that holds them, or the transaction that adds a row), not on every call, which would cost O(n) each time.
`racket/mutable-treelist` is the mutable cousin and is not used outside one function's body.

**Example: a table's rows.**

```racket
(require racket/treelist)
(define rows (treelist "a" "b" "c"))
(define rows* (treelist-set (treelist-add rows "d") 0 "A"))
(treelist-ref rows 0)                                         ; => "a": the old version is intact
(for/treelist ([r (in-treelist rows*)]) (string-upcase r))     ; => (treelist "A" "B" "C" "D")
```

### 4.3 Vectors

Not in a value: a vector is mutable unless made with `vector-immutable`, and its updates copy the whole thing. A
vector is fine inside one function and inside the text package's rope, which owns its leaves.

## 5. Text: the rope

**When.** The content of any document that is edited as text, and any text that can be large (a log, a file being
read). A `string` is for a name, a label, a single line in a message.

The text package (today `rackmac-text`, moving to Rally's repository under a neutral name, DECISIONS.md entry 4,
rally #122) supplies the pieces, all immutable:

| Piece | Type | What it is |
|-------|------|------------|
| Text | `text?` | the rope: chunks of UTF-8 in a balanced tree; offsets are code points |
| Change set | `changes?` | a description of an edit, made by `changes`, applied by `changes-apply`, inverted by `changes-invert`, composed by `changes-compose` |
| Marker | `marker` | a position that moves through a change set with `marker-map` |
| Decorations, properties | range sets | spans of values kept in an interval tree, mapped through change sets |
| History | `history?` | the undo tree of change sets |

**Rules.**

1. A text edit is a `changes` value inside a transaction (KERNEL.md); the document's new text is `changes-apply`
   of the old one. Nobody edits a rope in place, and nothing else holds a copy of the text as a string.
2. Every position that must survive an edit (a caret, a bookmark, a diagnostic) is a marker or a range-set entry and
   is mapped through the same change set. Never keep a raw offset across a transaction.
3. A format library reads bytes into a rope (`bytes->text`) and writes from one (`text->bytes`); it does not go
   through a string for the whole file.

**Example: one edit, with a position mapped through it.**

```racket
(require rackmac-text)                 ; the text package; renamed when it moves to Rally
(define t (string->text "hello world"))
(define c (changes (text-length t) (list (list 5 5 ","))))   ; insert "," at 5
(text->string (changes-apply c t))     ; => "hello, world"
(changes-map-pos c 6)                  ; => 7: the "w" moved one place right
```

The text package's own modules provide without `contract-out` today; they get contracts and Scribble as part of the
move (DECISIONS.md entry 4). Until then the kernel's text kind (#879) is the contracted boundary.

## 6. Sets

`racket/set` with `seteq` (symbols) or `set`; update with `set-add` and `set-remove`. Contract with
`(set/c elem/c #:kind 'immutable)`. A document's tags, the capabilities an extension holds and the modes active in
a scope are sets.

## 7. Protocols: racket/generic

**When.** Several struct types answer the same questions: every document kind is decoded, encoded and presented
(`gen:document`, #879); every value is presentable as text (`gen:presentable`, PRESENTATIONS.md).

**Rules.**

1. A protocol is a `define-generics` with a contract on each method, exported with its predicate.
2. A struct joins with `#:methods gen:name [...]`. A method that has a sensible default gets `#:fallbacks`.
3. A property with no methods (a marker such as "this kind is read-only") is a struct property
   (`make-struct-type-property`), not a generic.
4. `racket/class` is not used anywhere outside Rally's `host/` folders (ARCHITECTURE.md §3). No `send`, no `new`,
   no `%` names in the kernel, the services, the shell or an extension. An extension that wraps an outside API
   built on classes keeps the classes inside one private module and exposes functions over structs.

**Example: a task presents as text.**

```racket
(require racket/generic)
(define-generics presentable
  (present-text presentable))

(struct task (title done?) #:transparent
  #:methods gen:presentable
  [(define (present-text t)
     (string-append (if (task-done? t) "[x] " "[ ] ") (task-title t)))])

(present-text (task "Ship" #f))        ; => "[ ] Ship"
```

The old core's 518 `send` calls in `rackmac/ext` and its `buffer%` are what this replaces: a tab or document is a
value with generic operations, not an object with methods.

## 8. Dynamic context: parameters

**When.** Context that is ambient and rarely changes within one call tree: the logger, the clock, the current
custodian, a time budget, an output port for a report, a test's chunk size (`text-chunk-max` is one today).

**Not for.** The current document, the current selection, the current workspace. A command receives its context as
a value (ARCHITECTURE.md §2.4, KERNEL.md); a parameter would bring back Emacs's `current-buffer` and its global
state through a side door, and a worker thread would see the wrong one.

**Rules.**

1. Make one with `make-parameter` and a guard that checks the value (or a plain `make-parameter` with
   `(parameter/c clock/c)` on the provide).
2. Change it only with `parameterize`. Calling `(p v)` to set it is allowed only at program start, in the shell's
   entry point or a test's setup.
3. Name it `current-...` for state of the call tree and plainly (`text-chunk-max`) for a knob.

**Example: a clock the tests can stop.**

```racket
(define current-clock (make-parameter current-inexact-milliseconds))
(parameterize ([current-clock (λ () 0.0)])
  ((current-clock)))                   ; => 0.0
```

## 9. State: one registry

The kernel has one mutable cell for everything extensible: the registry, an immutable hash in one box
(ARCHITECTURE.md §2.5, #881). Every extension point is a kind; a kind is itself an entry; each entry carries its
owner, its definition site, its contract and its scope. This replaces the old core's ~122 module-level hashes and
76 `set-...!` setters (#868).

**Rules.**

1. A module that wants a table of things others can add to declares a registry kind (`define-registry-kind`,
   KERNEL.md), not a hash. A slot that the old core filled with `set-...!` (an injected function, a service) is a
   kind with one entry, replaced by registering a new entry (SERVICES.md).
2. The box changes only through the registry's functions, which build the new hash and swap it in with `box-cas!`,
   retrying if another thread won. A reader takes `(unbox ...)` once and works on that snapshot.
3. Unloading an owner removes exactly its entries. After load and unload the registry is `equal?` to what it was
   before: that is #881's test.

**Example: add, then remove by owner.** (The real API records the site with a macro and checks the entry against
its kind's contract.)

```racket
(struct entry (kind key value owner) #:transparent)
(define the-registry (box (hasheq)))           ; kind -> (hasheq key -> entry)

(define (registry-swap! f)
  (let retry ()
    (define old (unbox the-registry))
    (unless (box-cas! the-registry old (f old)) (retry))))

(define (registry-add! e)
  (registry-swap! (λ (r) (hash-update r (entry-kind e) (λ (es) (hash-set es (entry-key e) e)) (hasheq)))))

(define (registry-remove-owner! owner)
  (registry-swap!
   (λ (r) (for*/hasheq ([(kind es) (in-hash r)]
                        [kept (in-value (for/hasheq ([(k e) (in-hash es)] #:unless (eq? (entry-owner e) owner))
                                          (values k e)))]
                        #:unless (hash-empty? kept))   ; an emptied table goes, so unload is exact
            (values kind kept)))))
```

### 9.1 Where else mutation is allowed

| Place | Why | Form |
|-------|-----|------|
| The registry's box | late binding | §9 |
| The transaction stream and history | the one place change is recorded | owned by the kernel (KERNEL.md) |
| The kernel loop's own state (queue, Stop, scheduler) | time | threads, channels, `sync` |
| Caches | speed only: dropping one changes no result | §9.3 |
| Hosts and FFI | the edge | Rally `host/`, format libraries' FFI modules (PDFium) |
| Inside one function | a local accumulator that never escapes | `make-hash`, `vector`, `set!` on a local |

Anything else that needs `set!` at module level, a mutable struct or a mutable hash is a design question for
KERNEL.md, not a local decision, and gets an issue.

### 9.2 Not mutation

A `define` of an immutable value at module level, a `define-values` of a struct type, a parameter (§8) and a
contract are not state.

### 9.3 Caches

A cache maps an immutable key to a derived value (a parsed structure for a rope, the layout of a paragraph). It is a
`make-weak-hasheq` or an `ephemeron` table private to one module, behind a function whose result is the same with or
without the cache. A test runs the module's tests a second time with the cache disabled by a parameter and gets the
same answers.

## 10. Data files and manifests

**When.** An extension's manifest, a settings file, a snapshot for recovery, anything Rackmac writes and reads back.

**Rules.**

1. Read with `read`, inside `parameterize` with `read-accept-reader #f`, `read-accept-lang #f`,
   `read-accept-compiled #f`, `read-accept-box #f` and `read-accept-graph #f`. Never `eval`, `load`,
   `dynamic-require` or a `#lang` on a data file.
2. No parameter turns off `#s(...)` (which builds a prefab struct), hash literals or vector literals: checked on
   Racket 9.3, `read` with all five parameters off still returns a prefab struct for `#s(evil 1)`. The one kernel
   reader therefore walks the datum and rejects them, so a file can hold only lists, symbols, strings, numbers,
   booleans and keywords.
3. A file starts with its kind and a version: `(rackmac-settings 1 ...)`. Each value kind that persists has a
   contracted `decode` from that plain data to its structs and an `encode` back, and a property test that
   `(decode (encode v))` is `equal?` to `v`.
4. Prefab structs are for messages between places only, where both ends are this build of Rackmac.

_Pending owner decision: whether prefab structs may also go to disk, as ARCHITECTURE.md §3 now allows. This
section is written for the recommended answer (plain data on disk). If the owner keeps prefab on disk, rules 2 to 4
change and §3 of ARCHITECTURE.md stays as it is._

## 11. Contracts

1. `contract-out` on every binding a package's public modules provide, with real contracts: a value kind's `kind/c`,
   not `any/c`. `any/c` only for a truly polymorphic argument (the value a registry entry holds, whose kind's
   contract checks it).
2. Keyword arguments in the contract (`->*` with `#:key`), never in a rest list or an options hash.
3. Modules under a package's `private/` folder provide plainly; the public module that re-exports them puts the
   contract on. That is where the contract cost is paid once per call from outside.
4. On the typing path, if a contract costs measurable time in the keystroke benchmark, move the boundary outward
   (the caller is inside the package), never delete the contract; file a `tech-debt` issue if it stays.
5. Each public binding has a Scribble entry with an `@examples` block that runs (ARCHITECTURE.md §7).

## 12. Checks

Each rule above is checked by a test that runs in the laptop quick check, or by a tool that reports. Tests are
written with the first kernel modules (Core 1, #878 onward); each fails on the first offence in the kernel, the
services and the shell, with the file, line and rule.

| Rule | Check | How |
|------|-------|-----|
| No `#:mutable` struct, no `set-...!` field mutator (§2) | `tests/kernel-idiom-test.rkt` | read every module with `read-syntax`, find `#:mutable` in `struct` forms |
| No module-level mutable hash, vector or box outside §9.1 (§3, §9) | same test | find `make-hash`, `make-hasheq`, `make-weak-hash*`, `make-vector`, `box` at module level; an allow-list names the registry and the transaction log modules |
| No `set!` on a module-level variable (§9) | same test | fully expand the module and look for `set!` whose target is a module-level binding (the expander knows; grep does not) |
| No `racket/class` outside Rally `host/` (§7) | layering test, as ARCHITECTURE.md §7's "kernel has no GUI" | `module->imports`, transitively, for `racket/class` and `racket/gui` |
| Every public binding is contracted (§11) | export test, extending `tests/api-contract-lint-test.rkt`'s method to every public module of the new packages | `module->exports` plus `identifier-label-binding` to tell a `contract-out` wrapper from a bare export |
| No `any/c` in a value position of a contract (§11) | same export test, as a ratchet | a list of allowed `any/c` uses, each with a reason, that may only shrink |
| Every public binding has Scribble with an example (§11) | the doc test of ARCHITECTURE.md §7 | the Scribble index against the exports |
| `equal?` agrees with `equal-hash-code` (§2.1) | rackcheck property per kind with `gen:equal+hash` | |
| `decode` after `encode` is the identity (§10) | rackcheck property per persisted kind | |
| Data files cannot build structs (§10) | test of the kernel reader | feed it `#s(...)`, `#&`, `#hash(...)`, `#(...)`, `#0=`, `#reader` and `#lang`; each must be refused |
| Unload restores the registry (§9) | #881's test | `equal?` before load and after unload |
| Caches do not change results (§9.3) | per cache | the module's tests again with the cache off |
| Control flow (`for` over recursion, `match` over `car`/`cdr`, `define` over nested `let`) | Resyntax, default suite | `racket -l- resyntax/cli analyze --file FILE` on each changed module; reports, never fails (DEVELOPMENT.md) |
| Unused bindings, shadowing | `raco review` | CI's `idiom` job against `tools/review-baseline.rktd` |

Resyntax checks what it can rewrite, which is control flow and forms. The data rules here are prohibitions with no
mechanical rewrite, so tests check them. Resyntax accepts a project suite (`--refactoring-suite MODULE SUITE`);
rules worth writing for one (an `(set-box! b (f (unbox b)))` to a registry call, a `(hash-ref h k #f)` followed by
an `unless` to a default thunk) are an issue, not part of this specification.

## 13. From the old core

| Old core | New |
|----------|-----|
| `buffer%`, `document<%>`, `send` | a value kind: a struct with `gen:document` and `gen:presentable` |
| a module-level `make-hash` of things extensions add | a registry kind |
| `set-...!` to inject a function or a service | a registry entry in a service slot |
| `current-buffer`, `current-tab` | the command's context argument |
| `make-registry` in `owner.rkt` (mutable hash of `mcons` chains) | the one registry (§9) |
| a settings table with hand-written undo | a hash per scope, changed by transactions |
| an offset kept in a field across edits | a marker mapped through the change set |
