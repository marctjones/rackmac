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
folder); credentials the person stores through the platform keychain; the person's own code and the trust store
that records what they approved; the integrity of the app as shipped.

**Adversaries considered.**

1. A document, link or folder received from someone else.
2. An extension that is honest but buggy (now), or hostile (later: docs/TRUST.md §12).
3. Someone who tampers with what Rackmac depends on or ships (dependencies, CI, the app bundle).

**Out of scope.** Someone who already controls the person's operating-system account, or code the person chose to
trust. A trusted extension, like an Emacs package, can do anything the person can.

## The five trust boundaries

| Boundary | What crosses it | Threat | Controls | Open issues |
|---|---|---|---|---|
| Document to parser | Bytes of Markdown, Word, PDF, CSV, settings | Code runs on open; a parser exhausts memory or time; a link runs a program | Opening a document runs nothing; settings are parsed, never evaluated; link schemes are allow-listed with no shell; raw HTML dropped; remote pictures never fetched | docx size limits #861; local-program links #862; hostile-input tests for XML |
| Extension to kernel | Extension code and its callbacks | A mistake reaches files, other extensions or private data; a loop or leak freezes the editor | The four layers, a data manifest, consent pinned to content hash, capabilities as values, one owned invoker, limits (docs/TRUST.md) | Core 4 milestone: #908 to #911, #857, #860, #134 |
| Kernel to Rally and native code | Callbacks from the platform; foreign calls in Rally's hosts and `rally-platform` | A callback runs without its owner's limits; a foreign-call bug corrupts memory | Foreign calls only in Rally's `host/` and `rally-platform`; one guarded invoker for every host callback | rally #117, #118 |
| App to operating system | File writes, processes, opening files and links, the clipboard | A partial write loses a document; a shell string is injected; a file opens a program | Atomic saves that keep permissions; every subprocess takes an argument vector, never a shell string; the recovery store is 0700/0600; no telemetry and no network client | flush before rename #865; recovery retention #869 |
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

The current core on `develop` (`rackmac/*.rkt`, frozen since 2026-12-21 and replaced by the new kernel) has a
capability guard for third-party extensions that is **not a security boundary**. It is a per-thread filter on files
and the network and was bypassed in seven ways by test extensions in the evaluation of 2026-12-21: #851 to #856,
with #857 for limits. Its header comment (`rackmac/capabilities.rkt`) describes it as enforcement; the comments in
`rackmac/owner.rkt` and `rackmac/eval.rkt` ("hygiene, not a sandbox") are the accurate ones. Because the old core is
frozen and is deleted at the cut, those comments are not being rewritten; this page is the correction (#859).

No third-party extension exists and there is no way to install one, so nobody is exposed through this today. Do not
run extension code you would not run as your own until docs/TRUST.md's Core 4 milestone has landed.

The app bundle is not signed or notarized (#676), and Rackmac has no licence file yet (#863).
