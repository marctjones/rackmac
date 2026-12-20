;; Test files that may fail on the macOS CI runners, read by tools/sweep.rkt --known-failures (the format and rules are
;; in tools/linux-known-failures.rktd). Only timing tests belong here: on a shared runner their budgets measure the
;; neighbours' load as much as the code (decisions §11: the lead's quiet-machine A/B is what decides a regression).
(("repeat-test.rkt" "the recorder must cost under 1 µs a command; over it on shared runners (1.16 µs, 2026-12-20)" timing))
