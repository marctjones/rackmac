# Trust: layers, the manifest, consent and the capability broker

_Replaced in part on 2026-12-24 (DECISIONS.md, entry 22): there are no layers any more. Every part is held to its grants, whoever wrote it: [REDESIGN.md](REDESIGN.md) §3.3 to §3.5, and
[KERNEL.md](KERNEL.md) §9 for what is built. On 2026-12-26 the design was written again. The kernel holds documents, names, and Stop. A part’s code runs as that part, with the grants it was given. A part reads a document and draws its look through those grants. The shell is the window. A feature’s kind, look, and commands live in the part that owns them. A copy of the part carries that code._ The doors of §9.3 and the paths of §9.5 are built as [KERNEL.md](KERNEL.md) §9.5 says,
with these differences: a request may name a folder that holds something of Rackmac's own, which is then refused at each use; asking when a door is first used, and a data folder for each part (§9.2), are
not built. Where this page says "confined", read "a part"; §3, §4, §6 and §7 no longer hold, and `extension.rktd` is now `part.rktd`._

_Shown on 2026-12-26 against `develop` (#1052): `raco test rackmac-kernel/tests/attacks-test.rkt` passed 82 tests, and `raco test rackmac-parts/tests/trial-test.rkt` passed 8 tests and its two properties. Those runs are the language compartment and the replacement of documents and undo. The process compartment is still refused at load (#911, #980). The opening of this page still describes the layers that entry 22 replaced; the status note under it is the rule in force.

_Status: signed by the owner on 2026-12-21 at 15:52 UTC (#874), together with [SECURITY.md](../SECURITY.md). It
specifies concept 6 of [ARCHITECTURE.md](ARCHITECTURE.md), "Layers of trust", for the new kernel. The kernel's part
is built (`rackmac-kernel`, Core 1: owners, the one invoker, limits, the manifest reader, the loader); consent and
the broker are not. The old core's guard (`rackmac/capabilities.rkt`) is not this design and is not a security
boundary ([SECURITY.md](../SECURITY.md), "Known gaps"). The kernel's own pieces this page relies on (the owner record,
`current-owner`, `call-as-owner`, load and unload, the `capability?` struct, transactions) are specified in
`KERNEL.md`; this page states what trust requires of them._

## 1. What this page decides

| Question | Answer | Where it was decided |
|---|---|---|
| Who are we protecting against? | Honest code with bugs now; hostile code later, in a process of its own | Owner, 2026-12-21 (§2); DECISIONS.md entry 21 |
| What layers does code run in? | Kernel, services, trusted, confined | DECISIONS.md entry 1 (§3) |
| How does the person's own code get full power? | One approval per file, pinned to its content hash | DECISIONS.md entry 5 (§6) |
| May a confined extension replace a service? | Yes, when the person gave it access to that service | DECISIONS.md entry 21, in place of entry 9 (§4) |
| How is Run Selection approved? | Running it is the approval | Owner, 2026-12-21; DECISIONS.md entry 11 (§8) |
| How does a confined extension get authority? | Capability values handed to it by the broker after the person approves | §9 |

## 2. The threat model for code

The owner's decision (2026-12-21) is "both, in two steps".

**Step 1, now: accident protection.** A confined extension is assumed honest and possibly buggy: it may loop, leak
memory, write to the wrong folder or call an API it shouldn't. Confinement inside the process stops those mistakes
from reaching what the extension was not given. It is described in the product and in the docs as protection
against mistakes, never as a sandbox.

**Step 2, later: hostile code.** Code assumed hostile runs in a process of its own that holds no authority and talks to
the kernel only by messages (§12). Until step 2 is built, Rackmac offers no way to run code the person does not
trust, and says so: installing an extension is a statement that the person believes its author is honest.

**Trusted code is not confined at all.** Built-ins, the person's own code and code the person promoted have every
power the person has. That is Emacs's power, and it is the point of the trusted layer. The protection is that
nothing gets there without an act of the person, and that a file that changes loses it until approved again.

What the whole design promises, and what it does not:

| Promised | Not promised |
|---|---|
| Opening a document, a folder or a link runs no code from it | That a trusted extension cannot read, change or send anything the person can |
| Reading an extension's manifest runs nothing | That a confined extension in the same process cannot escape through a bug in Racket's runtime, a Racket library or Rally |
| A confined extension's mistakes stay within what it was handed | Protection against code the person chose to trust |
| A file placed in the code folder by something else gains no power | Protection against someone who already controls the person's account |
| Every stored callback runs as its owner, under its limits | Resistance to timing or other side channels |
| Stop and the deadline end a confined callback, even one that disables breaks | That step 1 stops a determined attacker (step 2 is for that) |

The other trust boundaries (documents to parsers, Rackmac to the operating system, the build to the shipped app) are
in [SECURITY.md](../SECURITY.md). This page covers the boundary between extension code and the kernel.

## 3. Stability, trust and authority are three questions

_Replaced on 2026-12-24 (DECISIONS.md, entry 22). What a part may do is its grants, and nothing else: [REDESIGN.md](REDESIGN.md) §3.3 to §3.5._

## 4. The four layers

_Replaced on 2026-12-24 (DECISIONS.md, entry 22). There are no layers: every part, shipped ones too, is held to its grants. A part may stand in for a service that it was given
(entry 21); the names of the requests are in [KERNEL.md](KERNEL.md) §9._

## 5. Units, identity and the manifest

### 5.1 A unit

A unit is what the person approves or installs: either a single `.rkt` file in the person's code folder, or a folder
with a manifest. Its identity is its **content hash**: SHA-256 (`sha256-bytes`, in `racket/base`) over the sorted
list of `(relative-path . file-hash)` pairs of every file in the unit, written with `write` and hashed once more.
`compiled/` folders are excluded from the hash and never loaded (§5.4).

A unit's name is a label for people. Grants and approvals are keyed by content hash and recorded with the name, so a
different unit with the same name inherits nothing, and a changed unit asks again (#853).

### 5.2 The manifest

A folder unit has a manifest, `extension.rktd`, next to its modules. A single file in the person's code folder needs
none: it is trusted or not loaded (§6).

```racket
;; extension.rktd: data, read and never evaluated
(extension
 (name "Invoice tools")
 (id "invoice-tools")                       ; a label; not identity
 (version "1.2.0")
 (api 1)                                    ; the stable API version it was written against
 (main "main.rkt")                          ; the module the loader requires
 (layer confined)                           ; requested: confined, or trusted (§7)
 (capabilities                              ; requests; nothing is active before the person approves (§9.3)
  (folder "~/Documents/Invoices" read)
  (folder "~/Documents/Invoices/out" read-write)
  (network "api.example.com" 443)
  (program "/usr/bin/git"))
 (source "https://example.com/invoice-tools"))   ; recorded at install; informational
```

The loader reads it with the kernel's one data reader ([DATA-IDIOMS.md](DATA-IDIOMS.md) §10, DECISIONS.md entry
10): plain `read` with `read-accept-reader`, `read-accept-lang` and `read-accept-compiled` set to `#f`, from a port
limited to 64 KiB, refusing every datum that is not plain data. That includes `#s(...)`, because plain `read`
builds a prefab struct from it and no reader parameter turns that off. The datum is then parsed
into an immutable `manifest` struct through a contract; anything that does not parse is refused with a message that
names the field. Nothing of the extension runs to read it, which closes #851 by construction: a declaration is data,
so there is no reader to subvert.

```racket
(provide
 (contract-out
  [struct manifest ([name string?] [id string?] [version string?] [api exact-positive-integer?]
                    [main relative-path?] [layer (or/c 'confined 'trusted)]
                    [requests (listof capability-request?)] [source (or/c #f string?)])]
  [read-manifest (-> path-string? manifest?)]))   ; raises exn:fail:rackmac:manifest, naming the field
```

### 5.3 Install

Installing is a command (#860). It copies the unit into `<config>/extensions/<content-hash>/`, records its source,
content hash, date and name in the trust store, and shows the manifest's requests in plain words before anything
loads. An installed unit starts in layer 3 whatever its manifest asks for; a request for `trusted` is shown as a
question (§7).

A folder or file that appears under `<config>/extensions/` without going through install has no trust-store record
and is not loaded. Rackmac lists it once in a message ("1 extension was added outside Rackmac and is not loaded")
with a command to install it.

### 5.4 Compiled code

Rackmac compiles every extension from its source, into a cache it owns, keyed by content hash
(`<cache>/compiled/<content-hash>/`). It never loads a `.zo` that ships inside a unit, and it loads source with
`read-accept-compiled` off. A unit cannot smuggle code past the restricted language as compiled bytes.

## 6. The person's own code (owner decision 5)

_Replaced on 2026-12-24 (DECISIONS.md, entry 22). A person's own part is approved like any other: by its files' content and what it asks for. How much it gets without asking is
decided on 2026-12-29 (entry 46): section 17._

## 7. Promoting an installed unit to trusted

_Replaced on 2026-12-24 (DECISIONS.md, entry 22). A part that needs everything asks for `(full)`, and the approval says what that means ([ELEMENTS.md](ELEMENTS.md) §4)._

## 8. Live code: Run Selection, Run Document, eval

| Path | Layer | Approval |
|---|---|---|
| Run Selection | Trusted | Selecting code and running it is the approval (owner, 2026-12-21) |
| Run Document | Trusted | The document's text is approved like a file in §6, pinned to its hash; a document that is an approved file at its current hash runs with no prompt |
| The Racket Console, where the person types (#684) | Racket: apart from Rackmac, without files, network or other programs. The part language: a part that was given nothing. A part of the person's: that part, with its grants | Typing is the approval |
| Run This Definition, with the program of a part of the person's in front | That part, with its grants, and only when it is on | Choosing it is the approval. A part, a script or the assistant that has the command run is refused |
| `eval-string` and evaluation from code | The caller's layer | None: it is only reachable from trusted code |
| A recorded action played back | The commands it names | None: a recording is data naming commands, never evaluated |
| "Show as Racket" output | Code like any other | It follows Run Selection or Run Document when the person runs it |

Run Selection has no file to pin. The owner decided (2026-12-21) that it is treated like typing: the person chose
the text and chose to run it, as with `eval-region` in Emacs. It is shown with a plain label ("Runs with full
access") in the command's help. Rejected: letting trust follow the document the selection came from (download tags
are unreliable across the three systems), and asking every time (prompts that train people to click through).

`eval-string` moves off the stable API. It is an internal of the trusted layer, and `#lang rackmac/extension`
provides no `eval`, no namespace, no `dynamic-require` and no module name resolver. So a confined extension cannot
reach internals through evaluation, which closes #856.

Opening a document never evaluates it. Settings are a text-first file parsed and never evaluated (carried decision
of 2026-10-17). Document kinds decode bytes into values with no code from the document; a test runs every
registered decoder with a security guard that refuses everything (§14).

## 9. Authority as values: the capability broker

### 9.1 No ambient authority for confined code

Confined code has no route to files, the network, processes, foreign calls, the environment or other extensions
except through capability values. It gets them from the broker, which is part of the kernel, and only after the
person approved them. A door that touches a resource takes a capability as an argument. No value, no access.

### 9.2 The baseline

Every confined unit has these without asking, because they reach nothing outside the unit:

- registering entries under its own owner, and removing its own entries;
- its own data folder, `<config>/data/<content-hash>/`, read and write;
- the values a command is handed in its context: the arguments it declared, the presentation it was invoked on. A
  command that declares a document argument receives that document, not every open document;
- timers and deferred calls through the kernel's scheduler, owned and limited;
- views it describes as data, drawn by the host inside its own region.

### 9.3 Capability kinds

| Kind | Payload | Grants | Typical grant |
|---|---|---|---|
| `folder` | a root path, `read` or `read-write` | Files under the root, links resolved (§9.5) | Manifest request, approved |
| `file` | one path, `read` or `read-write` | That file only | The person picks it in an open or save dialog: the dialog is the grant |
| `documents` | `read` or `read-write` | Every open document, not only those handed to a command | Manifest request, approved |
| `network` | a host and port | Connections to that host only | Manifest request, approved |
| `program` | an absolute path, or a name such as `"git"` for which the person points to the program | Running that program with an argument vector, never a shell string | Manifest request, approved |
| `clipboard-read` | none | Reading the clipboard (pasting by the person's own command needs none) | In context, when first used |
| `observe-input` | none | Seeing keys and text input outside its own views | Manifest request, shown in plain words |
| `open-with-system` | none | Opening a link or file through Rally's link service and its allow-list (#862) | Manifest request, approved |
| `environment` | variable names | Reading those environment variables | Manifest request, approved |

There is no capability for foreign calls, places, subprocesses by name, or kernel internals. A unit that needs them
must be trusted.

Approval of requests happens at install (one prompt, the requests grouped and in plain words), and in context when a
confined unit first uses a door it has no capability for: the prompt offers exactly the manifest's request, never
what the code probed, so a probe of `/` cannot offer the whole disk (#853). A request not in the manifest cannot be
granted; the unit must be updated, which changes its hash and asks again.

### 9.4 The value

A capability is an instance of the kernel's opaque `capability?` struct (`KERNEL.md`), declared `#:authentic` so it
cannot be impersonated by a chaperone, with no exported constructor. Only the broker makes one. It holds its kind,
its payload, its holder's owner and a reference to the broker's record, so the broker can revoke it: each door
checks the record on every use and raises `exn:fail:rackmac:revoked` if it is gone. A capability is not a place
message, so it cannot cross a place channel (§12).

```racket
(provide
 (contract-out
  [capability-kind (-> capability? (or/c 'folder 'file 'documents 'network 'program 'clipboard-read
                                         'observe-input 'open-with-system 'environment))]
  [capability-live? (-> capability? boolean?)]
  [capabilities-of (-> owner? (listof capability?))]        ; for the settings page and Explain
  [revoke-capability! (-> capability? void?)]))             ; internal: kernel and the settings service
```

Doors take the capability first. Examples, for the shape only; the stable API defines the list:

```racket
(provide
 (contract-out
  [folder-read-bytes (-> (folder-capability/c 'read) relative-path? bytes?)]
  [folder-write-bytes! (-> (folder-capability/c 'read-write) relative-path? bytes? void?)]
  [network-connect (-> network-capability/c (values input-port? output-port?))]
  [program-run (-> program-capability/c (listof string?) process-result?)]))
```

Granted and revoked capabilities are listed on a settings page (a service) and in Explain, per unit, with a revoke
button (#825).

### 9.5 Paths

A folder capability resolves every symbolic link in a requested path (`normalize-path`) and checks the resolved path
against the resolved root, refusing `..` after resolution. A link inside a granted folder that points outside it is
refused (#855). There is a window between the check and the open; in step 1 that is accepted, because it needs a
second process racing the extension, which is not an accident.

These are never grantable, to any confined unit, whatever the manifest says: `<config>/code/`,
`<config>/extensions/`, every other unit's data folder, the trust store, settings, recovery copies and session state,
and Rackmac's installation. The broker refuses a request that would include any of them.

## 10. The broker's own protection

### 10.1 Complete mediation

Every registry kind stores owned procedures, never bare ones, and the one invoker (`call-as-owner`, `KERNEL.md`;
Rally's invoker, rally #117, set to it) calls each as its owner. That holds for commands, listeners, filters,
hooks, presentations, timers and every Rally callback, so mediation holds by construction rather than by
remembering it at each call site (#852). The loader sets the owner; no public binding takes an owner from extension
code.

For a confined owner, the invoker:

- runs the callback on a thread under the owner's custodian, which has a memory limit
  (`custodian-limit-memory`; default 256 MiB, a setting);
- waits with a deadline (default 100 ms for a callback on the command loop; long work goes to the scheduler);
- on Stop or the deadline, ends the thread with `kill-thread`, which code cannot catch or disable;
- installs a security guard that refuses every file, network and link operation, as a second net under the
  restricted language (the kernel loads and instantiates the unit's modules before any callback runs): confined code should never reach a primitive the guard sees, and a test checks that it
  doesn't.

Three deadline or memory failures in a session turn the unit off until the person turns it on again (#857). For a
trusted owner, the invoker sets the custodian and blame but no guard; Stop and deadlines for trusted code are
specified in `KERNEL.md` ("Time").

### 10.2 The trust store

The trust store, `<config>/trust/trust.rktd`, holds every approval, install record and grant. It is written by the
kernel only, atomically (the same safe write as documents), and parsed through a contract on read. A malformed store
means nothing is trusted or granted, with a message that says so; it never means everything is. No setting, no
service and no API reachable by confined code writes it. Trusted code can, because trusted code can do anything the
person can.

### 10.3 Prompts

Approval and permission prompts are drawn by the shell in a region no extension view can draw into, and their
buttons answer only to the person's input, not to synthesized events. A confined view is clipped to its own region,
so it cannot imitate a prompt.

## 11. `#lang rackmac/extension`

Confined code is written in a restricted module language (#909).

- **It provides** a subset of `racket/base` without `eval`, `namespace-*`, `dynamic-require`, `load`, file and
  network primitives, `subprocess`, `getenv`, and the parameters that change authority (`current-security-guard`,
  `current-custodian`, `current-code-inspector`, `current-namespace`, `current-module-name-resolver`,
  `current-load`, `current-library-collection-paths`); `rackmac/api`; and an allow-list of pure libraries
  (`racket/list`, `racket/string`, `racket/match`, `racket/set`, `racket/treelist`, `racket/contract`,
  `racket/format`, `racket/math`, `json`, `syntax/parse` for macros). The allow-list is data in the kernel, with a
  test.
- **It refuses** at load every other `require`, including `ffi/unsafe`, `racket/unsafe/ops`, `'#%unsafe`,
  `'#%foreign`, `racket/place`, `racket/system`, `racket/sandbox` and `compiler/*` (#854). The refusal names the
  module and the unit.
- **It is compiled under a weaker code inspector** (`make-inspector` of the kernel's), so protected exports, which
  include the unsafe operations, are refused even if a require slipped through the allow-list.
- **Macros** run at expansion in the same language, so phase-1 code is confined too.
- **The reader** is the language's own; `#reader` and `#lang` lines other than `rackmac/extension` are refused.

## 12. Step 2: hostile code in a process of its own

_Built on 2026-12-31, as [PARTS-APART.md](PARTS-APART.md) says (#911). This section is the reasoning from before._

_Decided 2026-12-23 (DECISIONS.md, entry 21): a process in the system's sandbox, not a place. What follows was written for a place. The protocol stays: capabilities do not
cross it, and messages are plain data, written and read by the one data reader. A place can still be the first trial of it, but does not count as the boundary._

A unit treated as hostile runs apart (#911). The place is created by the kernel, loads only
`#lang rackmac/extension` code, and holds no capability: capabilities cannot cross a place channel. It sends requests
as place messages (immutable data: command declarations, transactions, view descriptions, door requests naming a
handle) and the kernel side, which holds the real capabilities, validates each message against a contract and acts
or refuses. Its interface is drawn from view data (rally C3, "Views as data"). Killing the place leaves the editor
running.

A place is not an operating-system boundary: it shares the process and address space with the editor. The boundary
in a place would be only the restricted language plus a message-only interface with no capability inside. The protocol is
designed so that the same unit runs in a separate operating-system process under the platform's own sandbox
with no change to its code. That process is what step 2 needs (#913). Its sandbox is to come from `rally/platform`, in a release of its own after 0.12
set; it will refuse to start rather than run unprotected.

## 13. Safe mode

Starting in safe mode (#134; a key held at launch, or `--safe`) loads the kernel, the default services and the
built-ins, and nothing from `<config>/code/` or `<config>/extensions/`. It is how a person recovers from their own
code or an extension that breaks startup, and it is shown in the title bar.

## 14. Checks

Each rule has a test, written in Core 4 (milestone 120) against the new kernel.

| Rule | Test |
|---|---|
| Reading a manifest runs nothing | A manifest beginning with `#reader`, `#lang` or compiled code is refused and nothing it names runs |
| Only source is loaded | A unit shipping a `.zo` that differs from its source loads the source's behaviour |
| Every stored callback runs as its owner | Over every registry kind: a confined entry's callback runs under its owner's custodian and guard |
| The bypasses of 2026-12-21 fail | The scripts for #851 to #856 (`/mnt/project-files/rackmac/security-eval/`, ported to the new API) each fail |
| Confined code cannot require unsafe modules | Each module on the refused list is refused at load; a protected export is refused under the weak inspector |
| Links do not escape a folder capability | A link inside a granted folder to a file outside it is refused |
| Private data is not grantable | A request for each never-grantable folder is refused by the broker |
| A changed own-code file loads only after approval | Change a file's bytes; it is not loaded until approved |
| No setting grants trust | No setting key changes any layer or grant (a test over the settings registry) |
| Stop ends a confined callback that disables breaks | A callback in `parameterize-break #f` loops; Stop ends it within the deadline |
| A memory limit ends a confined unit, not the editor | A unit allocating without bound is shut down; the editor keeps running |
| One unit cannot unload another | A confined unit's attempt to unload another unit is refused |
| Opening a document runs nothing | Every registered decoder runs under a guard that refuses everything and starts no process |

## 15. What this replaces

| Old | New |
|---|---|
| A `capabilities` submodule read with the full reader (`rackmac/capabilities.rkt`) | `extension.rktd`, read as data (§5.2) |
| A security guard per thread, used as a sandbox | Capabilities as values, the restricted language, the guard only as a second net (§9 to §11) |
| Declared capabilities active at once | Requests, active only after approval (§9.3) |
| Grants keyed by file name | Approvals and grants keyed by content hash (§5.1) |
| Callbacks re-entering the guard only where someone remembered | One invoker for every stored callback (§10.1) |
| The `own-extensions-use-internals` setting (#843) | One approval per own-code file, pinned to its hash (§6) |
| `eval-string` on `rackmac/api` | An internal of the trusted layer (§8) |
| The config folder writable by every extension | Code, trust, settings and recovery never grantable; a data folder per unit (§9.5) |
| A file copied into `ext/` runs at next launch | Install with provenance; unknown files are not loaded (§5.3) |

## 16. Open questions

These do not block the specification; each has an issue and will be asked when its stage starts.

- The default limits (256 MiB, 100 ms) are starting values, to be measured against the typing gate in Core 4.
- Which capability requests are grouped into one line of the install prompt, from the permission research cited in
  the evaluation (Felt et al. 2012: few, grouped, asked in context).

## 17. What is asked, and how often (DECISIONS.md, entry 46)

This is how it is built. Where an earlier section says otherwise, this one holds.

### 17.1 Whose code it is

| Whose | How it comes to be so | To turn it on |
|---|---|---|
| The person's own | New Command, Save Recording, Customize a Copy and Change This Definition make it. Or the person said so in the question | Nothing is asked, except for what 17.3 lists |
| Somebody else's | Any other folder with a part, and whatever the assistant or Claude Code wrote | The person approves exactly these files, with what they ask for |

The kernel's file has, for each part of the person's own, the SHA-256 of its files as Rackmac last wrote them. Saving a file in Rackmac updates that. A file with other content was written by another program, such as one
that syncs, so the part is asked about before it is loaded. Ticking "This is my own part" there ends that for this part: whoever writes in another editor is asked once and not at each save.

Opening a file still runs nothing.

### 17.2 What is restricted

| Permission | Requests | Not asked |
|---|---|---|
| Files elsewhere | `file`, `folder` | What is in a folder of notes, or is an open document's file |
| The network | `network`, `open-with-system`, and links that a part has Rackmac open | |
| Other programs | `program` | |
| What may be secret | `environment`, `clipboard-read`, `observe-input` | |
| Full access | `full` | |

Saved passwords have no door, so no part reaches them but one with full access. All else, such as the open documents, is not restricted, and a part of the person's own has it without asking for it in `part.rktd`.
Taking a name that is somebody else's, and standing in for a service, are written there and not asked about.

### 17.3 When it is asked

- **When a door is used** (`permit!` in `private/permission.rkt`). In a command, the command ends, what it had changed is put back, and it is run again when the person allows it. So nothing waits, and the window goes on. Work on a thread
  of the part's own waits for the answer; Stop ends the wait. While a part starts, it is not loaded, and is loaded when the person allows it.
- **When the part is loaded**, for what acts by being there: `full`, and using or going round a command, a service or a function that reaches outside, or that pastes what was copied. Going round a function of a part is asked as whatever that part may do. That closes the way round
  through a change to one of Rackmac's own parts: a changed copy, a patch and a wrap run as the person's part and not as Rackmac's own, and none of them gets access that was not asked for.

The question is in a window of its own. It comes to the front for what the person has just begun. For work that goes on by itself a bar in the main window says that a part is waiting, and takes no keyboard.

### 17.4 How often

*Ask each time* is for each run of a command, or once for each load for work that no command began. *Ask once* is for each part and each exact thing, such as one host, and is kept. *Only tell me* says it in the status line and the Activity Log. The levels are in the
kernel's file, which no part can write, and are set in Tools > Parts. They are not settings, since a part that may change the documents may change the settings.

### 17.5 What this protects against, and what not

It protects against mistakes, and against not knowing: a part that does more than the person thought says so before it does. It is no sandbox.

- The person's own parts run inside Rackmac's process. A program that is written to get out of its compartment may be able to. A part that somebody else made runs in a program of its own in the
  system's sandbox since 2026-12-31 ([PARTS-APART.md](PARTS-APART.md)), unless the person lets it run inside or the system has no sandbox.
- A part with full access is held to nothing once it is allowed.
- A part sees the documents it is used in, and one that is allowed one host can send them there. The question says so.
- A part that may change the open documents can change the program of a part that is open there. The person then sees it and saves it as their own.
- Another program that runs as the person can write the kernel's file, and with it all these answers.
- After "This is my own part", what other programs write into that part is not noticed.
- *Never ask* is what it says.
