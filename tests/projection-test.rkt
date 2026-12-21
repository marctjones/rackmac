#lang racket/base
;; Lists that are not documents as text (rackmac/projection.rkt; docs/TEXT-FIRST-SURFACES-DESIGN.md
;; §4): a list (the Library's, a panel's) and the picker each give their rows
;; as text (indented by depth, a tab between columns), their selection, Select All and Find; the
;; picker's own ⌘C and ⌘A; the last list with the keyboard; and Open as Document, in the palette
;; and the Library's right-click menu.
(require "headless-host.rkt")   ; first: the picker is a Rally window, on the headless host
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class racket/list racket/string "picker-driver.rkt" (only-in "../rally/input.rkt" shortcut-mod)
         "../rackmac/projection.rkt" "../rackmac/ui/projection-copy.rkt" "../rackmac/ext/base/projection-commands.rkt"
 "../rackmac/picker.rkt"
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/context-menu.rkt"
         "../rackmac/platform.rkt"
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? buffer-length buffer-substring))

(define fr #f)   ; never shown
(define copied '())
(projection-clipboard-writer (lambda (s time) (set! copied (cons s copied))))

;; A plain list that has the keyboard, as the Library's or a panel's: rows as text, and its selection
(define rows-list%
  (class* object% (list-projection<%>)
    (super-new)
    (init-field title rows)
    (field [sel #f])
    (define/public (projection-text) (string-join rows "\n"))
    (define/public (projection-title) title)
    (define/public (projection-selected-text) sel)
    (define/public (projection-select-all!) (set! sel (projection-text)))
    (define/public (projection-find! s forward?) #f)))

(test-case "Copy from a projection: the selection, or nothing"
  (define lst (new rows-list% [title "Recent"] [rows '("Memo.md")]))
  (set-field! sel lst "Memo.md")
  (set! copied '())
  (check-equal? (copy-projection! lst) "Memo.md")
  (check-equal? copied '("Memo.md"))
  (set-field! sel lst #f)
  (check-false (copy-projection! lst) "nothing selected: nothing copied")
  (check-equal? copied '("Memo.md")))

(test-case "Open as Document: the projection's text in a new document named after it"
  (define lst (new rows-list% [title "Recent"] [rows '("One.md" "Two.md")]))
  (note-projection-focus! lst)   ; the list had the keyboard, as a click in it gives it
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

;; ---- the picker, through its real window -----------------------------------------------------

(define items '(("Save" "⌘S" save) ("Save As…" "⇧⌘S" save-as) ("Undo" "⌘Z" undo)))
(define (run-pick script)
  (run-picker (lambda () (pick "Commands" items #:detail-heading "Shortcut"))
              (lambda (lb) (script lb) (send lb key! 'escape))))

(test-case "the picker's rows: ⌘C copies the highlighted row, ⌘A then ⌘C copies them all, Find moves"
  (set! copied '())
  (define seen #f)
  (run-pick (lambda (lb)
              (set! seen (list (is-a? lb list-projection<%>) (send lb projection-title) (send lb projection-text)))
              (send lb focus-list!)                    ; ⌘C and ⌘A copy the list when it has the keyboard
              (send lb key! #\c #:mods (list shortcut-mod))
              (send lb key! #\a #:mods (list shortcut-mod))
              (send lb key! #\c #:mods (list shortcut-mod))
              (send lb projection-find! "undo")
              (set! seen (append seen (list (send lb projection-selected-text))))))
  (check-equal? seen (list #t "Commands" "Save\t⌘S\nSave As…\t⇧⌘S\nUndo\t⌘Z" "Undo\t⌘Z"))
  (check-equal? (reverse copied) (list "Save\t⌘S" "Save\t⌘S\nSave As…\t⇧⌘S\nUndo\t⌘Z")))
