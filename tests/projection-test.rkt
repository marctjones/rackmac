#lang racket/base
;; Lists that are not documents as text (rackmac/projection.rkt; docs/TEXT-FIRST-SURFACES-DESIGN.md
;; §4): the Library's painted list, the Outline, a panel's list and the picker each give their rows
;; as text (indented by depth, a tab between columns), their selection, Select All and Find; the
;; picker's own ⌘C and ⌘A; the last list with the keyboard; and Open as Document, in the palette
;; and the Library's right-click menu.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list
         "../rackmac/projection.rkt" "../rackmac/ui/projection-copy.rkt" "../rackmac/ext/base/projection-commands.rkt"
         "../rackmac/ext/library/ui/sidebar.rkt" "../rackmac/ui/bench-list.rkt" "../rackmac/ext/library/ui/outline.rkt" "../rackmac/picker.rkt"
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/context-menu.rkt"
         "../rackmac/platform.rkt"
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? buffer-length buffer-substring))

(define fr (new frame% [label "projection test"] [width 300] [height 400]))   ; never shown
(define copied '())
(projection-clipboard-writer (lambda (s time) (set! copied (cons s copied))))

(test-case "the Library's painted list: rows as text, folder contents indented"
  (define lst (new bench-list% [parent fr] [title "Folders"]))
  (define alpha (add-bench-row! lst "Alpha.md" 'alpha))
  (define clients (add-bench-row! lst "Clients" 'clients #:folder? #t))
  (define acme (add-bench-row! clients "Acme.md" 'acme))
  (send clients open)
  (check-true (is-a? lst list-projection<%>))
  (check-equal? (send lst projection-title) "Folders")
  (check-equal? (send lst projection-text) "Alpha.md\nClients\n  Acme.md")
  (check-false (send lst projection-selected-text))
  (send lst select-quietly! alpha)
  (check-equal? (send lst projection-selected-text) "Alpha.md")
  (send lst projection-select-all!)
  (check-equal? (send lst projection-selected-text) (send lst projection-text) "Select All, then Copy takes every row")
  (check-true (send lst projection-find! "acme"))
  (check-eq? (send lst get-selected) acme)
  (check-equal? (send lst projection-selected-text) "  Acme.md" "Find ends Select All")
  (check-true (send lst projection-find! "ALPHA"))
  (check-eq? (send lst get-selected) alpha "wraps around, ignoring case")
  (check-false (send lst projection-find! "zebra"))
  (send lst on-focus #t)
  (check-eq? (last-focused-projection) lst))

(test-case "the Outline: headings as text, indented by level"
  (define o (new outline-list% [parent fr]))
  (define t (heading-row 1 "Title" #f))
  (define p (heading-row 2 "Part" #f))
  (send o set-rows! (list t p))
  (check-equal? (send o projection-text) "Title\n  Part")
  (check-true (send o projection-find! "part"))
  (check-equal? (send o projection-selected-text) "  Part")
  (send o set-rows! (list (empty-outline-row "No headings yet.")))
  (check-equal? (send o projection-text) "" "the empty-state row is not text"))

(test-case "Copy from a projection: the selection, or the whole text of a plain one"
  (define lst (new bench-list% [parent fr] [title "Recent"]))
  (define r (add-bench-row! lst "Memo.md" 'memo))
  (send lst select-quietly! r)
  (set! copied '())
  (check-equal? (copy-projection! lst) "Memo.md")
  (check-equal? copied '("Memo.md"))
  (send lst select-quietly! #f)
  (check-false (copy-projection! lst) "nothing selected: nothing copied")
  (check-equal? copied '("Memo.md")))

(test-case "Open as Document: the projection's text in a new document named after it"
  (define lst (new bench-list% [parent fr] [title "Recent"]))
  (add-bench-row! lst "One.md" 1)
  (add-bench-row! lst "Two.md" 2)
  (send lst on-focus #t)
  (check-true (command-enabled? (find-command 'open-as-document)))
  (run-command 'open-as-document)
  (define b (current-buffer))
  (check-true (text-engine-buffer? b) "an engine tab (G2)")
  (check-equal? (buffer-substring 0 (buffer-length b) b) "One.md\nTwo.md")
  (check-true (send b is-modified?) "unsaved, so closing it asks")
  (check-regexp-match #rx"^Recent" (send (current-buffer) get-name))
  (check-not-false (memq 'open-as-document
                         (for/list ([it (context-items)] #:when (eq? (context-item-group it) 'library))
                           (context-item-command it)))
                   "in the Library's right-click menu"))

;; ---- the picker, through its real modal dialog -------------------------------------------------

(define items '(("Save" "⌘S" save) ("Save As…" "⇧⌘S" save-as) ("Undo" "⌘Z" undo)))
(define (dialog) (for/first ([w (get-top-level-windows)] #:when (is-a? w dialog%)) w))
(define (key ch) (if (mac?) (new key-event% [key-code ch] [meta-down #t]) (new key-event% [key-code ch] [control-down #t])))
(define (run-pick script)
  (define done? #f)
  (define step
    (new timer% [interval 30]
         [notify-callback (lambda ()
                            (define d (dialog))
                            (when (and d (not done?) (send d is-shown?))
                              (set! done? #t)
                              (send step stop)
                              (script d (first (send d get-children)))
                              (send d show #f)))]))
  (define watchdog (new timer% [notify-callback (lambda () (define d (dialog)) (when d (send d show #f)))]))
  (send watchdog start 8000 #t)
  (begin0 (pick "Commands" items #:detail-heading "Shortcut")
          (send step stop)
          (send watchdog stop)))

(test-case "the picker's rows: ⌘C copies the highlighted row, ⌘A then ⌘C copies them all, Find moves"
  (set! copied '())
  (define seen #f)
  (run-pick (lambda (d lb)
              (set! seen (list (is-a? lb list-projection<%>) (send lb projection-title) (send lb projection-text)))
              (send lb focus-list!)                    ; ⌘C and ⌘A copy the list when it has the keyboard
              (send d on-subwindow-char lb (key #\c))
              (send d on-subwindow-char lb (key #\a))
              (send d on-subwindow-char lb (key #\c))
              (send lb projection-find! "undo")
              (set! seen (append seen (list (send lb projection-selected-text))))))
  (check-equal? seen (list #t "Commands" "Save\t⌘S\nSave As…\t⇧⌘S\nUndo\t⌘Z" "Undo\t⌘Z"))
  (check-equal? (reverse copied) (list "Save\t⌘S" "Save\t⌘S\nSave As…\t⇧⌘S\nUndo\t⌘Z")))
