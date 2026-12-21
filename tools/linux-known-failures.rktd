;; Test files that fail on Linux (GTK under Xvfb), recorded when the Linux CI job began to gate (2026-12-20,
;; decisions §12, hardening 12a). tools/sweep.rkt --known-failures reads this list: each file still runs and
;; keeps its log, a failure here does not fail the job, a new failure does, and a listed file that passes fails
;; the job until its line is removed, so the list only shrinks. An entry ending in `timing` passes or fails with
;; the runner's load and is not held to "remove when it passes". Every line names its cause; fixing the cause
;; is 12b or the test's owner's work, never a reason to skip the test on macOS.
(
 ;; Tests that build a macOS key event (meta-down = Command) under (current-platform 'mac). Keymaps resolve
 ;; "Mod" when a binding is made, with the real platform, so on Linux the bindings are Ctrl and the faked
 ;; Command key matches nothing. Fix: build the event with the host's Mod key (tests/mod-key.rkt), and assert a
 ;; Mac-only key rule (Cmd+Option+1, Command-Right) only on the Mac, with the Windows and Linux rule elsewhere.
 ("find-row-test.rkt" "faked Command key: Command-G")
 ("lib-search-test.rkt" "expects the Mac's shortcut label ⇧⌘F; Linux shows Ctrl+Shift+F")
 ("lib-search-fts4-test.rkt" "runs lib-search-test.rkt's checks, so expects the Mac's shortcut label ⇧⌘F; Linux shows Ctrl+Shift+F")
 ("md-format-test.rkt" "asserts the Mac's Cmd+Option+1 for Heading 1")
 ("md-engine-commands-test.rkt" "asserts the Mac's Cmd+Option+1 for Heading 1")
 ("md-toolbar-test.rkt" "expects the Mac's shortcut labels (⌥⌘1) in the Heading popup")
 ("menu-kinds-test.rkt" "faked Command key: toggle-comment in a code file")
 ("panel-chrome-test.rkt" "Command-S and a form field's own Command keys, asserted with the Mac's rules")
 ("text-engine-plain-text-test.rkt" "asserts the Mac's Command-Right (line end); Linux uses End")
 ("workflow-test.rkt" "faked Command keys: ⇧⌘P, ⌥⌘F")
 ("table-grid-test.rkt" "faked Command keys on the grid")
 ("text-engine-features-test.rkt" "faked Command key: selection after a key")
 ("text-engine-f3-inline-test.rkt" "faked Command-click opens a link")
 ("region-keymap-test.rkt" "faked Command-click: the innermost region takes it")
 ("shortcuts-file-test.rkt" "binds Cmd-Shift-F12 and expects it to be Mod-Shift-F12, true only on macOS")
 ;; The Word view is NSTextView, off on Linux and Windows (docx-view-available? is (mac?)); these tests drive
 ;; the view and meet no-view%. Fix: 12b item 2, the Word view on the engine.
 ("docx-bold-unload-test.rkt" "Word view is macOS-only (no-view%)")
 ("docx-comments-edit-test.rkt" "Word view is macOS-only (no-view%)")
 ("docx-inline-format-test.rkt" "Word view is macOS-only (no-view%)")
 ("docx-format-test.rkt" "Word view is macOS-only (no-view%)")
 ("docx-view-edit-test.rkt" "Word view is macOS-only (no-view%)")
 ("docx-track-test.rkt" "Word view is macOS-only (no-view%)")
 ("docx-review-test.rkt" "Word view is macOS-only (no-view%)")
 ("docx-view-test.rkt" "Word view is macOS-only (no-view%)")
 ;; Pixel and font-metric expectations measured with macOS fonts (row heights, widths, wraps).
 ("gfx-test.rkt" "a text width measured with macOS fonts")
 ("text-engine-row-geometry-pin-test.rkt" "pinned row geometry measured with macOS fonts")
 ("text-view-spike-test.rkt" "a wrap point measured with macOS fonts")
 ("text-engine-f0-view-test.rkt" "frames compared at a scroll position measured with macOS fonts")
 ;; Other Linux differences, each to be looked at by its owner.
 ("lang-test.rkt" "expects Ctrl-F4 unbound after unload; on Windows and Linux it is a default binding (close the tab)")
 ("appearance-test.rkt" "a GTK callback object is applied as a procedure (appearance.rkt's light/dark switch)")
 ("window-render-test.rkt" "a GTK callback object is applied as a procedure (dark-mode render)")
 ("md-copy-test.rkt" "rich copy: the GTK clipboard has no styled snips (12b item 1)")
 ("lib-watch-test.rkt" "file watching: a descriptor per watched folder is a macOS (kqueue) expectation")
 ("recovery-test.rkt" "a restore failure is reported once per tick, not once: passes or fails with the machine's speed" timing)
 ("scribble-preview-test.rkt" "Racket's error text on Linux keeps the file:line:col prefix the message parser expects gone")
 ("repeat-test.rkt" "the recorder must cost under 1 µs a command" timing)
 ;; Fail on the GitHub Ubuntu runner, pass in a local Ubuntu container with Racket 9.3 (2026-12-20); the job prints
 ;; each failing file's report, which says why.
 ("launch-files-test.rkt" "fails on the CI runner only" runner)
 ("lib-sidebar-test.rkt" "fails on the CI runner only" runner)
 ("text-engine-print-zoom-test.rkt" "fails on the CI runner only" runner)
 ("toolbar-layout-test.rkt" "fails on the CI runner only" runner))
