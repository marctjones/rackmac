# Security

Rackmac is pre-release software developed by one person. This page says how to report a vulnerability, what
Rackmac protects and from whom, and which known gaps are open. The design for extension code is in
[docs/TRUST.md](docs/TRUST.md).

## Reporting a vulnerability

Report it privately through GitHub: on this repository's **Security** tab, choose **Report a vulnerability**. Please
don't open a public issue for it. Include the commit you tested, your operating system, and the smallest steps or
file that shows the problem.

Expect an acknowledgement within a week. A confirmed problem gets a fix on `develop` and an advisory naming you,
unless you ask not to be named. There is no bug bounty.

Rally, the widget toolkit (`rally/`, a separate repository), and the format libraries in this repository follow the
same policy; report a Rally problem here until Rally's repository has its own channel (rally #144).

## Supported versions

There is no release yet. Only `develop` is supported, and fixes land there.

## What Rackmac protects

**Assets.** The person's documents and folders; unsaved work (recovery copies and session state in the config
folder); earlier versions of documents (in the data folder, readable by the person alone); credentials the person stores through the platform keychain; the person's own code and the trust store
that records what they approved; the integrity of the app as shipped.

**Adversaries considered.**

1. A document, link or folder received from someone else.
2. An extension that is honest but buggy (now), or hostile (later: docs/TRUST.md §12).
3. Someone who tampers with what Rackmac depends on or ships (dependencies, CI, the app bundle).

**Out of scope.** Someone who already controls the person's operating-system account, or code the person chose to
trust. A trusted extension, like an Emacs package, can do anything the person can.

## The six trust boundaries

| Boundary | What crosses it | Threat | Controls | Open issues |
|---|---|---|---|---|
| Document to parser | Bytes of Markdown, Word, PDF, CSV, settings | Code runs on open; a parser exhausts memory or time; a link runs a program | Opening a document runs nothing; settings are parsed, never evaluated; link schemes are allow-listed with no shell; raw HTML dropped; remote pictures never fetched; PNG, JPEG, GIF and BMP pictures and PDF files are decoded in programs of their own, in the system's sandbox ([docs/PICTURES.md](docs/PICTURES.md), section 3) | docx size limits #861; local-program links #862; hostile-input tests for XML |
| Extension to kernel | Extension code and its callbacks | A mistake reaches files, other extensions or private data; a loop or leak freezes the editor | A manifest as data, approval of exactly these files for what is not the person's own, a question at the first use of what is restricted, grants as values, a compartment with limits for each part, one owned invoker (docs/KERNEL.md §9) | Core 4 milestone: #908 to #911, #857, #860, #134 |
| Kernel to Rally and native code | Callbacks from the platform; foreign calls in Rally's hosts and `rally-platform` | A callback runs without its owner's limits; a foreign-call bug corrupts memory | Foreign calls only in Rally's `host/` and `rally-platform`; one guarded invoker for every host callback | rally #117, #118 |
| App to operating system | File writes, processes, opening files and links, the clipboard | A partial write loses a document; a shell string is injected; a file opens a program | Atomic saves that keep permissions; every subprocess takes an argument vector, never a shell string; the recovery store is 0700/0600; no telemetry and no network client | flush before rename #865; recovery retention #869 |
| Another program to Rackmac | Requests of Claude Code or the like, over the loopback | A program reads documents unnoticed, or a model that a document steered changes something | Off until the person turns it on, and at each start; a token in a file of the person's alone; the person is asked about each program; no request acts, and each part that is offered goes through the person's two answers ([docs/CLAUDE-CODE.md](docs/CLAUDE-CODE.md)). A program that runs as the person is out of scope | #1067 |
| Build to shipped app | Racket, packages, CI actions, the macOS bundle | A tampered dependency or an unsigned app | Standard Racket distribution only, no new dependencies without the owner's approval; CI is manual-only | action pins and dependency record #864; signing and notarization #676 |

## Rules for anyone changing Rackmac

- Nothing in a document runs. A new document kind decodes bytes into a value with no code from the document, and
  has limits on size, depth and count with a test that feeds it hostile input.
- Data files (settings, manifests, the trust store, recovery) are plain, versioned S-expressions read by the
  kernel's one data reader (reader extensions off, prefab `#s(...)` refused; docs/DATA-IDIOMS.md §10), parsed
  through a contract, and written atomically. They are never evaluated.
- Every subprocess takes an argument vector. No shell strings, anywhere.
- No network client without an owner decision.
- Every stored callback is registered under an owner and called through the invoker.
- A security claim in a comment or a document says exactly what the code enforces. "Accident protection" and
  "sandbox" are different words.
- A security finding that is not fixed in the change gets an issue whose title starts with `[security]`; a shipped
  workaround also gets the `tech-debt` label.

## Known gaps

**A compartment protects against mistakes, and not against a program that means harm.** The person's own parts and Rackmac's have one, inside Rackmac's own process.

**A part that somebody else made runs in a program of its own**, in the system's sandbox, which has no files, network or other programs ([docs/PARTS-APART.md](docs/PARTS-APART.md)). It gets what the person allowed from Rackmac, one request at a time. What stays open:

- The person can let such a part run inside Rackmac, or say that it is their own. Then only the compartment holds it. The question says so.
- On a system without a sandbox it runs inside Rackmac, and the question says so.
- What it was allowed it can misuse. A part that may read a folder and connect to a host can send the one to the other.
- It sees the text that one of its commands is used in.
- The sandbox is Rally's, and has had no review by anybody from outside.

### When a part asks

A part asks before it first uses a file elsewhere, the network, another program, or what may be secret, and before it is turned on with full access. The person sets how often, in Tools > Parts. Code the person writes in Rackmac is
turned on without a question; what came from elsewhere, or was changed by another program, is approved first. This helps the person to know what a part does. It is no sandbox. What it does not protect against is listed in
[docs/TRUST.md](docs/TRUST.md), section 17.5.

### What a part is allowed

The approval says for each request what it allows, also where that is more than its name says (`request-words`, `rackmac-kernel/private/question.rkt`). These allow the most:

- **`(full)`** is held to no list. The part can do all that the person can on the computer, also read, delete and send files.
- **`(view elements)`** lets a part draw its own controls. What it gives them, such as how they draw and what a click does, runs as the part, with only what it was given. But a control
  reaches past its own place: it can draw over the rest of the window, take over the keyboard, and replace what was copied (docs/ELEMENTS.md, section 5). What the person
  pastes goes to the control that has the keyboard, so to the part when that is its own. By itself it cannot read what was copied: a paste that the part sets off is refused
  without `(clipboard-read)` (#1063). It can also make the window hang, and Stop cannot end that. The part's own code is ended after some seconds, but not what it has the
  window do (#940).
- **`(documents read)`** gives the settings too, which are a document. It lets a part change how documents look and what a key types in them, so a part can change a text as the person types.
  **`(documents change)`** and **`(call (service settings))`** let it change the settings, except the kernel's own and which part provides a service.
- **`(call (command paste-as-markdown))`**, `paste-formatted` and `paste-with-formatting` give a part what was copied, without `(clipboard-read)`: it can have the command run at any time, in a document
  that one of its own commands was used in, and read the words there (#1063).
- **`(notes tasks)`** gives a part the tasks, headings and properties in all notes, and lets it tick tasks off, besides what it does with files of its own kinds.
- **`(open-with-system)`** opens any web address, and an address can carry what the part knows to a website.
- **`(file ... read-write)`** and **`(folder ... read-write)`** let a part delete too.
- **A part that asks for nothing** sees the document in front. It can change that document once the person uses one of its commands.

The old core (`rackmac/`, frozen and not in use) has a guard for extensions that is no security boundary: it was got round in seven ways (#851 to #856, #859). It is deleted at the cut (#907).

The app bundle is not signed or notarized (#676).
