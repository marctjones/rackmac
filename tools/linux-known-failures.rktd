;; Test files that fail on Linux (GTK under Xvfb), recorded when the Linux CI job began to gate (2026-12-20,
;; decisions §12, hardening 12a). tools/sweep.rkt --known-failures reads this list: each file still runs and
;; keeps its log, a failure here does not fail the job, a new failure does, and a listed file that passes fails
;; the job until its line is removed, so the list only shrinks. An entry ending in `timing` passes or fails with
;; the runner's load and is not held to "remove when it passes". Every line names its cause; fixing the cause
;; is 12b or the test's owner's work, never a reason to skip the test on macOS.
(
 ;; Tests that build a macOS key event (meta-down = Command) under (current-platform 'mac). Keymaps resolve
 ;; "Mod" when a binding is made, with the real platform, so on Linux the bindings are Ctrl and the faked
 ;; Command key matches nothing. Fix: build the event with the host's Mod key (tests/rally-window.rkt's
 ;; fake-key-event% #:mod-down), and assert a Mac-only key rule only on the Mac (#632).
 ("lib-search-test.rkt" "expects the Mac's shortcut label ⇧⌘F; Linux shows Ctrl+Shift+F")
 ("lib-search-fts4-test.rkt" "runs lib-search-test.rkt's checks, so expects the Mac's shortcut label ⇧⌘F; Linux shows Ctrl+Shift+F")
 ("text-engine-features-test.rkt" "faked Command key: selection after a key")
 ("region-keymap-test.rkt" "faked Command-click: the innermost region takes it")
 ("shortcuts-file-test.rkt" "binds Cmd-Shift-F12 and expects it to be Mod-Shift-F12, true only on macOS")
 ;; Pixel and font-metric expectations measured with macOS fonts (row heights, widths, wraps): #709, rally#45.
 ("gfx-test.rkt" "a text width measured with macOS fonts")
 ("text-engine-row-geometry-pin-test.rkt" "pinned row geometry measured with macOS fonts")
 ("text-engine-f0-view-test.rkt" "frames compared at a scroll position measured with macOS fonts")
 ;; Other Linux differences, each to be looked at by its owner.
 ("lang-test.rkt" "expects Ctrl-F4 unbound after unload; on Windows and Linux it is a default binding (close the tab)")
 ("lib-watch-test.rkt" "file watching: a descriptor per watched folder is a macOS (kqueue) expectation (#712)")
 ;; Timing.
 ("recovery-test.rkt" "a restore failure is reported once per tick, not once: passes or fails with the machine's speed" timing)
 ("repeat-test.rkt" "the recorder must cost under 1 µs a command" timing)
 ;; Fail on the GitHub Ubuntu runner, pass in a local Ubuntu container with Racket 9.3 (2026-12-20); the job prints
 ;; each failing file's report, which says why.
 ("launch-files-test.rkt" "fails on the CI runner only" runner)
 ("lib-sidebar-test.rkt" "fails on the CI runner only" runner)
 ("text-engine-print-zoom-test.rkt" "fails on the CI runner only" runner)
 ("toolbar-layout-test.rkt" "fails on the CI runner only" runner))
