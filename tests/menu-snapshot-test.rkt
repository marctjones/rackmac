#lang racket/base
;; Menu snapshot (#289, menu-tools): the full menu bar's titles and item labels, in order, for
;; a prose document and a code document, with every feature module loaded (app.rkt, as
;; tests/shortcuts-test.rkt does), so every menu item that exists is in it. A drift test -- when
;; an issue changes what either document type shows, this fails and the golden snapshots below
;; are the thing to update, deliberately, alongside it. They differ by the Format menu, which
;; only prose documents show (md-format.rkt's #:when; frame.rkt hides an empty top menu).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/string racket/file
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         "../rackmac/command.rkt"
         "../rackmac/app.rkt"   ; every feature module, so their menu items are in the snapshot
         "builtins.rkt")        ; every built-in extension (Publishing, Export, Text tools, Tables, Comments…): no longer in app.rkt

;; File > New from Template (#353) rescans its Templates folder every time it opens, and seeds
;; a fresh default location with three examples -- and snapshotting every submenu below opens
;; this one too. Without redirecting the config dir, that scan/seed would land on the real
;; ~/.config/rackmac/Templates on whoever runs this test, same reason lib-new-note-test.rkt and
;; friends redirect RACKMAC_HOME before touching anything that reads or writes it.
(void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-menusnap~a" 'directory))))

(define f (make-main-frame))                ; hidden: show is never called

;; Menu items carry their shortcut baked into the label (command-menu-label, frame.rkt): four
;; spaces then the key on macOS, a tab then the key on Windows. Stripped so the snapshot reads
;; as plain menu structure regardless of platform.
(define (strip-shortcut s)
  (regexp-replace #px"(\t.*|  .*)$" s ""))

;; A submenu (Editor Theme, Open Recent, Extensions) is a nested menu%; everything else is a
;; leaf item or a separator. Recurses so any depth of submenu is captured.
(define (snapshot-menu m)
  (send m on-demand)
  (for/list ([item (in-list (send m get-items))]
             ;; File > Open with Docling… exists only on a Mac that has the docling command
             ;; (rackmac/docling-open.rkt), so the snapshot leaves it out
             #:unless (and (not (is-a? item separator-menu-item%)) (not (is-a? item menu%))
                           (regexp-match? #rx"^Open with Docling" (send item get-label))))
    (cond
      [(is-a? item separator-menu-item%) "---"]
      [(is-a? item menu%) (cons (send item get-label) (snapshot-menu item))]
      [else (strip-shortcut (send item get-label))])))

(define (snapshot-menu-bar)
  (for/list ([m (in-list (send (send (main-frame) get-menu-bar) get-items))])
    (cons (send m get-label) (snapshot-menu m))))

;; A prose (Markdown) document: every menu, the Format menu included. File and View follow the
;; HIG's order for the standard items (Close before Save, Export before Revert/Print; Show
;; Toolbar, Show Library and Full Screen in View), with Rackmac's own items grouped around them.
(define golden-prose
  '(("File" "New Note" ("New from Template" "Call note" "Meeting note" "Memo") "Open…" "Quick Open…" ("Open Recent" "Files you open appear here.")
     "Import Word Document…" "Add Folder…" "Quick Capture…" "New Note of Kind…" "Remove Folder…" "---"
     "Close Tab" "Reopen Closed Tab" "Save" "Save As…" "Save All"
     "Export to Word…" "Export as PDF…" "Reload from Disk" "Print…" "Export Slides as PDF…" "---"
     "Next Tab" "Previous Tab" "---" "Settings…" "---" "Quit")
    ;; Edit follows the HIG's order (Undo | Clipboard | Find | Spelling), then the groups a note
    ;; writer uses; the code editor's line commands come last, dimmed in a note (#:when code).
    ("Edit" "Undo" "Redo" "Repeat" "---" "Cut" "Copy" "Paste" "Select All" "Select Line" "---"
     "Find…" "Find and Replace…" "Find Next" "Find Previous" "Go to Line…" "Search Library…" "---"
     ("Spelling" "Check Spelling While Typing" "Check Document Now") "---"
     ;; (Edit > Track Changes, group 60, is a .docx's own: absent here, docs/UI-DESIGN.md §2.10.1)
     "Insert Date" "Insert Date and Time" "New Comment…" "---"
     "Sort Lines" "Wrap to Width" "Trim Trailing Whitespace" "Swap Words" "Swap Lines"
     ("Change Case" "UPPERCASE" "lowercase" "Title Case") "---"
     "Toggle Comment" "Duplicate Line" "Delete Line" "Move Line Up" "Move Line Down"
     "Indent Lines" "Outdent Lines")
    ("Format" "Bold" "Italic" "Inline Code" "Strikethrough" "---" "Insert Link…" "Insert Horizontal Rule" "Insert Table" "---"
     "Heading 1" "Heading 2" "Heading 3" "Body Text" "---"
     "Bulleted List" "Numbered List" "Checklist" "Quote" "---" "Mark Done" "---"
     ;; #414, #415: table structure commands (menu-order 60-66)
     "Insert Row Above" "Insert Row Below" "Insert Column Left" "Insert Column Right"
     "Delete Row" "Delete Column" "Sort Table by Column")
    ("View" "Zoom In" "Zoom Out" "Actual Size" "---"
     "Show Toolbar" "Show Library" "Show Markdown Source" "Word Wrap" "Show Comments" "Show Structure" "Collapse Section" "Expand Section" "Collapse All Sections" "Expand All Sections" "---"
     ("Editor Theme" "Use System Setting" "Light" "Dark") "Toggle Full Screen" "Split" "Close Pane" "---"
     "Show Activity Log" "Show Slides" "Present Slides" "Today" "Note Fields" "Notes by Kind" "---" "Command Palette…" "Set Language…")
    ("Tools" "Run Selection" "Run Document" "---" "Scratch Pad" "Edit Templates" "New Code File…" "---"
     ("Extensions" "Customize with Code" "Reload Extensions" "List Extensions")
     "---" "Start Recording" "Stop Recording" "---" "Word Count"
     "---" "Start Timer…" "Start Timer on This Note" "Stop Timer" "Time Report")  ; #121; toolbar-menus audit
    ("Help" "What Does This Key Do?" "Keyboard Shortcuts" "Explain a Command…" "Explain a Setting…" "Start Screen"
     "Explain a Language…" "Explain This Spot" "Shortcuts as Text" "What Does This Do?…" "Get Pollen" "---" "About Rackmac")))

;; A code document: the same menus without Format.
(define golden-code
  '(("File" "New Note" ("New from Template" "Call note" "Meeting note" "Memo") "Open…" "Quick Open…" ("Open Recent" "Files you open appear here.")
     "Import Word Document…" "Add Folder…" "Quick Capture…" "New Note of Kind…" "Remove Folder…" "---"
     "Close Tab" "Reopen Closed Tab" "Save" "Save As…" "Save All"
     "Export to Word…" "Export as PDF…" "Reload from Disk" "Print…" "Export Slides as PDF…" "---"
     "Next Tab" "Previous Tab" "---" "Settings…" "---" "Quit")
    ("Edit" "Undo" "Redo" "Repeat" "---" "Cut" "Copy" "Paste" "Select All" "Select Line" "---"
     "Find…" "Find and Replace…" "Find Next" "Find Previous" "Go to Line…" "Search Library…" "---"
     ("Spelling" "Check Spelling While Typing" "Check Document Now") "---"
     ;; (Edit > Track Changes, group 60, is a .docx's own: absent here, docs/UI-DESIGN.md §2.10.1)
     "Insert Date" "Insert Date and Time" "New Comment…" "---"
     "Sort Lines" "Wrap to Width" "Trim Trailing Whitespace" "Swap Words" "Swap Lines"
     ("Change Case" "UPPERCASE" "lowercase" "Title Case") "---"
     "Toggle Comment" "Duplicate Line" "Delete Line" "Move Line Up" "Move Line Down"
     "Indent Lines" "Outdent Lines")
    ("View" "Zoom In" "Zoom Out" "Actual Size" "---"
     "Show Toolbar" "Show Library" "Show Markdown Source" "Word Wrap" "Show Comments" "Show Structure" "Collapse Section" "Expand Section" "Collapse All Sections" "Expand All Sections" "---"
     ("Editor Theme" "Use System Setting" "Light" "Dark") "Toggle Full Screen" "Split" "Close Pane" "---"
     "Show Activity Log" "Show Slides" "Present Slides" "Today" "Note Fields" "Notes by Kind" "---" "Command Palette…" "Set Language…")
    ("Tools" "Run Selection" "Run Document" "---" "Scratch Pad" "Edit Templates" "New Code File…" "---"
     ("Extensions" "Customize with Code" "Reload Extensions" "List Extensions")
     "---" "Start Recording" "Stop Recording" "---" "Word Count"
     "---" "Start Timer…" "Start Timer on This Note" "Stop Timer" "Time Report")  ; #121; toolbar-menus audit
    ("Help" "What Does This Key Do?" "Keyboard Shortcuts" "Explain a Command…" "Explain a Setting…" "Start Screen"
     "Explain a Language…" "Explain This Spot" "Shortcuts as Text" "What Does This Do?…" "Get Pollen" "---" "About Rackmac")))

;; The Edit items that are for code only: the same set of names in both documents (the HIG's
;; "disable the action instead of hiding it"), dimmed in a note and lit in a code file. Sort
;; Lines and Change Case are not in it: Word has both, so a note keeps them. The theme toggle is
;; palette-only (the Editor Theme submenu is the menu-level control).
(define code-only-edit-items
  '(goto-line toggle-comment duplicate-line delete-line indent-lines outdent-lines
    wrap-to-width trim-trailing-whitespace swap-words swap-lines move-line-up move-line-down))
(define (edit-item-enabled? name)
  (send (menu-for-title "Edit") on-demand)
  (send (menu-item-for name) is-enabled?))

(test-case "the code editor's Edit items are dimmed in a note and lit in a code file"
  (define note (new-buffer! "prose2.md" #:mode 'markdown-mode))
  (set-current-buffer! note)
  (for ([n code-only-edit-items]) (check-false (edit-item-enabled? n) (format "~a dimmed in a note" n)))
  (for ([n '(sort-lines select-line)])
    (check-true (edit-item-enabled? n) (format "~a stays available in a note" n)))
  (define code (new-buffer! "code2.rkt" #:mode 'racket-mode))
  (set-current-buffer! code)
  (for ([n code-only-edit-items]) (check-true (edit-item-enabled? n) (format "~a lit in a code file" n))))

(test-case "the menu bar matches the golden snapshot for a prose document"
  (define b (new-buffer! "prose.md" #:mode 'markdown-mode))
  (set-current-buffer! b)
  (check-equal? (snapshot-menu-bar) golden-prose))

(test-case "the menu bar matches the golden snapshot for a code document: no Format menu"
  (define b (new-buffer! "code.rkt" #:mode 'racket-mode))
  (set-current-buffer! b)
  (check-equal? (snapshot-menu-bar) golden-code))

(test-case "the two snapshots differ by the Format menu only"
  (check-equal? (filter (lambda (m) (not (equal? (car m) "Format"))) golden-prose) golden-code))

(test-case "⌘, is Settings…, not Customize with Code, and the latter has no default key (#289)"
  (check-equal? (default-key-strings 'open-settings 'mac) '("Mod-,"))
  (check-equal? (default-key-strings 'customize-with-code 'mac) '()))

(test-case "Customize with Code, Reload Extensions and List Extensions are off the top menus"
  (check-false (command-menu (find-command 'customize-with-code)))
  (check-false (command-menu (find-command 'reload-init)))
  (check-false (command-menu (find-command 'list-extensions)))
  (check-not-false (find-command 'customize-with-code) "still runnable by name")
  (check-equal? (command-category (find-command 'customize-with-code)) "Extensions"))
