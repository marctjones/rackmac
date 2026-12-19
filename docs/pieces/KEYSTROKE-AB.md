# KEYSTROKE-AB (with SWEEP-FAST): as built, 2026-12-19

Piece of `docs/PLAN-2026-12-18-BEYOND-EMACS.md` (§10) from `docs/HARD-PARTS-PLAN-2026-12-19.md` §3.1 and §3.3.
New files only: `tools/keystroke-ab.rkt`, `tools/keystroke-ab-worker.rkt`, `tests/keystroke-ab-test.rkt`
(and, for SWEEP-FAST, `tools/sweep.rkt`, `tests/sweep-tool-test.rkt`, `tests/data/sweep-fixtures/`).

## What it is

```
racket tools/keystroke-ab.rkt [--mode plain|formatted|carets N|launch] [--rounds R] [--keys K] WORKTREE-A WORKTREE-B
```

One tool for the three gates that were each measured by a one-off method (5%, 10%, 16 ms; 12 to 30 ms, 12 ms,
41 ms at load 14 to 35). It prints the two medians, the A/A spread and a verdict, and exits 0 when B is "no
slower than A beyond the A/A spread", 1 when it is slower, 2 when the tree does not have the mode.

## Method

- **Each measurement is its own process**, started from the worktree it measures. The worker
  (`tools/keystroke-ab-worker.rkt`, always the driver's copy) loads the tree's modules by path with
  `dynamic-require`, so a tree needs no copy of the tool and a branch that renames a module shows as
  "not supported on this tree (reason)" instead of a crash.
- **Rounds alternate A, B and A' (A again), starting from a different one of the three each round**, so the three meet
  the same load and none is always first. The default is 7 rounds; the baseline below used 9.
- **A measurement** is the median of K = 40 keystrokes after 5 that are not counted, each with a minor GC first
  (as `tools/structure-bench.rkt` and `tools/text-view-spike/key-profile.rkt` do). A side's figure is the median of
  its rounds; A's is A and A' pooled.
- **The A/A spread** is |median A - median A'|: the same tree twice, the noise the comparison must beat. A lucky spread
  near zero is not a gate, so the spread used is at least 2% of A (5% for launch, which moves more).
  **Verdict:** B - A at most the spread used.
- **Modes**
  - `plain`: the 300 KB note (`rackmac-markdown/tests/fixtures/notes-300k.md`) in a real `text-view%` of a hidden frame
    (never shown, `render-frame` as `key-profile.rkt`), caret half way, one character: `insert-string!`,
    `show-caret!`, `render-frame`.
  - `formatted`: the same note as a Markdown state (`make-engine-state #:kind 'markdown` plus the structure provider's
    transaction), a decorated view: styles, folds, replacements.
  - `carets N`: N carets spread over the note, **the model alone** (`make-editor-state`, then `multi-insert-transaction`
    applied, no view): CURSORS' first measurement. It runs today because SEL-MODEL's `multi.rkt` is on `main`; a tree without
    `multi-insert-transaction` prints "not supported on this tree".
  - `launch`: wall time of `racket main.rkt` with `RACKMAC_SMOKE=1` and a throwaway `RACKMAC_HOME` holding a one-command
    `init.rkt` (the smoke run's own check): the modules loaded, `init.rkt` and the built-in extensions loaded, the main
    window built and never shown, the smoke checks, exit. It is "time to a built window", not time to a painted first tab;
    it includes the smoke checks (the same in both trees). Good for "launch adds no more than
    N ms" gates (EXT-LOADER's 50 ms) as a difference between trees.
- **Not measured:** the system's event path (a key through the OS), compositing on screen, and a window that is shown.

## Baseline: `main` against `main` (this worktree, product code of `c4171af`), 9 rounds

Machine load was 14 to 35 throughout (shared with pdfe and other sessions); load averages are printed with each run.

| Mode | A (pooled) | B | A' | A/A spread used | B - A | Verdict |
|---|---|---|---|---|---|---|
| plain (ms/keystroke) | 4.03 | 4.01 | 3.89 | 0.14 | -0.02 | no slower |
| formatted (ms/keystroke) | 6.63 | 6.75 | 7.11 | 0.48 | +0.12 | no slower |
| carets 100 (ms/keystroke, model only) | 0.50 | 0.49 | 0.50 | 0.01 | -0.01 | no slower |
| carets 1 (ms/keystroke, model only) | 0.005 | 0.005 | 0.005 | 0.000 | 0.000 | no slower |
| launch (ms) | 2350 | 2408 | 2350 | 118 | +59 | no slower |

(plain, formatted and the first carets runs used the first version's A, unpooled; the launch row is the second run, with the
pooled baseline and the 5% floor. The first launch run, with a 2% floor and unpooled A, called `main` against itself
"slower" (B - A = 169 against 89): the reason for the 5% floor and the pooled baseline.)

What the numbers say, for the gates:

- A Formatted keystroke in the 300 KB note costs about 7 ms through the view (transaction, caret, frame). The figures
  quoted in `TEXT-ENGINE-DESIGN.md:368` (12 to 30 ms) were another method (the structure field's transaction alone, a
  different state), so the two are not comparable. The A/A spread is 0.5 ms, **about 7% of it**: so MD-3's "within 10%" gate is only a little wider than the noise at
  this load; use `--rounds 15` and read the spread as well as the verdict.
- 100 carets in the model alone: 0.5 ms a keystroke. CURSORS' 16 ms needs the view's drawing of 100 carets and the
  per-range planner to cost less than about 15 ms together; the model is not the risk.
- Launch to a built window is about 2.3 s on this machine at this load, the A/A spread about 5%: a 50 ms launch gate
  (the owner's) is a difference of 2%, **below the noise of one run**: measure a built-in's launch cost with a
  `--mode launch` of the tree with against the tree without the extension and `--rounds 15`, or measure the
  extension's own `load-builtin-extensions!` call in process, not the whole launch.

## Findings in passing (not fixed: no product code)

- **`notes-300k.md` starts with a bare `---` line that never closes.** Markdown reads it as front matter whose fields are
  `#f`, and `front-matter-summary` in `rackmac/text-engine/md-engine-folds.rkt:142` takes `(assoc k fields)` of `#f`:
  the Formatted state of that fixture cannot be built (`assoc: not a proper list: #f`). A person's note that opens
  with a lone `---` line would do the same: a bug for MD-3, or MD-LIB's front-matter reader to return `'()`. The tool
  replaces that first line with `# Notes` (three bytes) so that all modes type into the same text.
- The `launch` figure includes `racket`'s start and the loading of every compiled module; it was not split into
  stages (not measured).

## Using it

- A gate in a brief says: "`racket tools/keystroke-ab.rkt --mode formatted --rounds 15 <main checkout> <branch worktree>` prints
  'B no slower than A beyond the A/A spread'". Run it with both trees compiled (`raco make`), after the branch's tests.
- A test of the arithmetic is `tests/keystroke-ab-test.rkt`; the processes are measured, not tested.
