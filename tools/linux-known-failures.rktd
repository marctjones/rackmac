;; Test files that fail on Linux (GTK under Xvfb), recorded when the Linux CI job began to gate (2026-12-20,
;; decisions §12, hardening 12a). tools/sweep.rkt --known-failures reads this list: each file still runs and
;; keeps its log, a failure here does not fail the job, a new failure does, and a listed file that passes fails
;; the job until its line is removed, so the list only shrinks. An entry ending in `timing` passes or fails with
;; the runner's load and is not held to "remove when it passes". Every line names its cause; fixing the cause
;; is 12b or the test's owner's work, never a reason to skip the test on macOS.
(
 ;; Timing: each passes in this container (2026-12-21, #793, after the GUI tests moved to the headless host).
 ("recovery-test.rkt" "a restore failure is reported once per tick, not once: passes or fails with the machine's speed" timing)
 ("repeat-test.rkt" "the recorder must cost under 1 µs a command" timing)
 ;; Fail on the GitHub Ubuntu runner, pass in a local Ubuntu container with Racket 9.3 (2026-12-20); the job prints
 ;; each failing file's report, which says why.
 ("launch-files-test.rkt" "fails on the CI runner only" runner)
 ("lib-sidebar-test.rkt" "fails on the CI runner only" runner)
 ("text-engine-print-zoom-test.rkt" "fails on the CI runner only" runner)
 ("toolbar-layout-test.rkt" "fails on the CI runner only" runner))
