#lang racket/base
;; Drives the restyled command palette and the shortcut cheat sheet with the same
;; polling-timer technique as picker-test.rkt: no fixed sleeps, and a watchdog closes the
;; modal dialog so a regression fails instead of hanging. docs/UI-DESIGN.md §2, §7.3;
;; issues #257, #30, #31, #39.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/mode.rkt" find-mode))
(require (only-in "../rackmac/buffer-api.rkt" buffer-length insert-text buffer-selection-start buffer-selection-end set-buffer-selection!))
(require rackunit racket/class racket/gui/base racket/list
         "../rackmac/picker.rkt" "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/editor.rkt" "../rackmac/ui/palette.rkt")

(define (dialog) (for/first ([w (get-top-level-windows)] #:when (is-a? w dialog%)) w))
(define (key code) (new key-event% [key-code code]))

;; Polls until the modal dialog opened by `thunk` is actually up, runs `script` once, and has
;; a watchdog so a regression fails instead of hanging.
(define (run-dialog thunk script)
  (define done? #f)
  (define step
    (new timer% [interval 30]
         [notify-callback (lambda ()
                            (define d (dialog))
                            (when (and d (not done?) (send d is-shown?))
                              (set! done? #t)
                              (send step stop)
                              (script d)))]))
  (define watchdog (new timer% [notify-callback (lambda () (define d (dialog)) (when d (send d show #f)))]))
  (send watchdog start 8000 #t)
  (begin0 (thunk)
          (send step stop)
          (send watchdog stop)))

(define (tf-of d) (car (send d get-children)))
(define (lb-of d) (cadr (send d get-children)))
(define (footer-of d) (caddr (send d get-children)))

(define (type! d q)
  (define tf (tf-of d))
  (send tf set-value q)
  (send tf command (new control-event% [event-type 'text-field])))

;; ---- placement (pure) ------------------------------------------------------

(test-case "palette placement centers horizontally and sits ~15% down from the frame top"
  (let-values ([(x y) (dialog-placement 100 200 1000 700 640 440)])
    (check-equal? x (+ 100 (quotient (- 1000 640) 2)))
    (check-equal? y (+ 200 (inexact->exact (round (* 700 0.15)))))))

;; ---- palette items: columns, category, recents -----------------------------

(test-case "palette items carry title, shortcut, name, search fields and a category"
  (check-not-false (find-mode 'markdown-mode) "markdown-mode is registered: its Language is required above")
  ;; with no document open, Paste and Select All do not apply and rank last (menus follow the document)
  (set-current-buffer! (new-buffer! "palette-items.md" #:mode 'markdown-mode))
  (define items (palette-items))
  (define (item-for name) (or (findf (lambda (it) (eq? (caddr it) name)) items) (error 'test "missing ~a" name)))
  (check-equal? (car (item-for 'paste)) "Paste")
  (check-equal? (list-ref (item-for 'paste) 4) "Edit" "category falls back to the command's menu")
  (check-equal? (list-ref (item-for 'command-palette) 4) "View"))

(test-case "category: #:category wins, else the menu, else General"
  (define-command (palette-cat-none) #:help "Test." (void))
  (define-command (palette-cat-menu) #:menu "Tools" #:help "Test." (void))
  (define-command (palette-cat-own) #:category "Custom" #:menu "Tools" #:help "Test." (void))
  (define (cat name) (list-ref (findf (lambda (it) (eq? (caddr it) name)) (palette-items)) 4))
  (check-equal? (cat 'palette-cat-none) "General")
  (check-equal? (cat 'palette-cat-menu) "Tools")
  (check-equal? (cat 'palette-cat-own) "Custom"))

(test-case "recents come first (still true with the 5-field item shape)"
  (run-command 'select-all)
  (check-equal? (caddr (car (palette-items))) 'select-all))

;; toolbar-menus audit: after the recents, commands that apply to the current document rank
;; above those whose #:when says they do not, so a note writer's palette leads with what works
;; in a note; the code-only commands stay listed, further down.
(test-case "commands that apply to the document rank above the ones that do not"
  (check-not-false (find-mode 'markdown-mode) "markdown-mode is registered: its Language is required above")
  (define b (new-buffer! "palette-rank.md" #:mode 'markdown-mode))
  (set-current-buffer! b)
  (define names (map caddr (palette-items)))
  (define (index-of* n) (let loop ([l names] [i 0]) (cond [(null? l) #f] [(eq? (car l) n) i] [else (loop (cdr l) (add1 i))])))
  (check-false (command-enabled? (find-command 'toggle-comment)))
  (check-true (command-enabled? (find-command 'zoom-in)))
  (check-true (< (index-of* 'zoom-in) (index-of* 'toggle-comment)) "Zoom In before the dimmed Toggle Comment")
  (check-not-false (index-of* 'toggle-comment) "the dimmed command is still listed")
  (define first-disabled (for/first ([n names] [i (in-naturals)]
                                     #:when (and (not (memq n (recent-commands))) (not (command-enabled? (find-command n)))))
                           i))
  (for ([n names] [i (in-naturals)] #:when (> i first-disabled))
    (check-false (and (command-enabled? (find-command n)) (not (memq n (recent-commands))))
                 (format "~a (enabled) ranks after a disabled command" n))))

;; ---- the dialog itself -------------------------------------------------------

(test-case "the palette's columns are Command, Category, Shortcut"
  (check-equal? command-palette-columns (list "Command" "Category" "Shortcut")))

(test-case "the footer shows help text and the key hint, and updates on Down"
  (void
   (run-dialog
    (lambda () (run-command 'command-palette))
    (lambda (d)
      (type! d "paste")
      (check-regexp-match #rx"Insert the clipboard" (send (footer-of d) get-label))
      (check-regexp-match #rx"move.*run.*close" (send (footer-of d) get-label))
      (type! d "zoom")
      (define before (send (footer-of d) get-label))
      (send d on-subwindow-char (tf-of d) (key 'down))
      (define after (send (footer-of d) get-label))
      (check-not-equal? before after "moving the selection changes the footer")
      (send d on-subwindow-char (tf-of d) (key 'escape))))))

;; FIX-LIVE-1: the palette dims what does not apply instead of only ordering it last.
(test-case "an inapplicable command's item says so, and an applicable one's does too"
  (check-not-false (find-mode 'markdown-mode) "markdown-mode is registered: its Language is required above")
  (set-current-buffer! (new-buffer! "palette-applies.md" #:mode 'markdown-mode))
  (define items (palette-items))
  (define (item-for name) (findf (lambda (it) (eq? (caddr it) name)) items))
  (check-false (list-ref (item-for 'toggle-comment) 5) "Toggle Comment does not apply in a note")
  (check-true (list-ref (item-for 'zoom-in) 5))
  (check-equal? (length (item-for 'zoom-in)) 6))

(test-case "a recent command that no longer applies is dimmed, with 'Does not apply here' in the footer"
  (check-not-false (find-mode 'markdown-mode) "markdown-mode is registered: its Language is required above")
  (set-current-buffer! (new-buffer! "palette-dim.md" #:mode 'markdown-mode))
  (void
   (run-dialog
    (lambda () (run-command 'command-palette))
    (lambda (d)
      (type! d "toggle comment")
      (check-true (send (lb-of d) dimmed-row? 0) "the row is drawn in the disabled ink")
      (check-regexp-match #rx"Does not apply here" (send (footer-of d) get-label))
      (type! d "")
      (type! d "zoom in")
      (check-false (send (lb-of d) dimmed-row? 0) "an applicable command is lit")
      (check-false (regexp-match? #rx"Does not apply here" (send (footer-of d) get-label)))
      (send d on-subwindow-char (tf-of d) (key 'escape))))))

(test-case "the footer updates on a mouse selection too"
  (void
   (run-dialog
    (lambda () (run-command 'command-palette))
    (lambda (d)
      (type! d "zoom")
      (define footer (footer-of d))
      (define before (send footer get-label))
      (send (lb-of d) set-selection 1)
      (send (lb-of d) command (new control-event% [event-type 'list-box]))
      (define after (send footer get-label))
      (check-not-equal? before after "a mouse selection change updates the footer too")
      (send d on-subwindow-char (tf-of d) (key 'escape))))))

(test-case "no-results state: a helpful row, and Enter does nothing (returns #f)"
  (check-false
   (run-dialog
    (lambda () (palette-pick "Command Palette" (palette-items)))
    (lambda (d)
      (type! d "zzzzqqqqnomatch")
      (check-regexp-match #rx"No commands match 'zzzzqqqqnomatch'" (send (lb-of d) get-string 0))
      (check-regexp-match #rx"Check the spelling" (send (footer-of d) get-label))
      (send d on-subwindow-char (tf-of d) (key #\return))))))

(test-case "Enter in the palette runs the highlighted command"
  (define b (new-buffer! "palette-enter-test"))
  (set-current-buffer! b)
  (insert-text "hello world" b)
  (set-buffer-selection! 0 0 b)
  (run-dialog
   (lambda () (run-command 'command-palette))
   (lambda (d)
     (type! d "select all")
     (send d on-subwindow-char (tf-of d) (key #\return))))
  (check-equal? (buffer-selection-start b) 0)
  (check-equal? (buffer-selection-end b) (buffer-length b)))

;; ---- existing pick callers still work with the extended picker.rkt ---------

(test-case "Set Language asks for its Language in the palette's argument stage (with its footer)"
  (void
   (run-dialog
    (lambda () (run-command 'set-language))
    (lambda (d)
      (check-equal? (length (send d get-children)) 3 "the field, the list and the footer saying what it asks for")
      (send d on-subwindow-char (tf-of d) (key 'escape))))))

(test-case "the Line Endings picker still works"
  (void
   (run-dialog
    (lambda () (run-command 'set-line-endings))
    (lambda (d)
      (send d on-subwindow-char (tf-of d) (key 'escape))))))

;; ---- the shortcut cheat sheet (#39) -----------------------------------------

(test-case "the cheat sheet's columns name both platforms"
  (check-equal? cheat-sheet-columns (list "Command" "Category" "macOS" "Windows")))

(test-case "the cheat sheet lists both platforms, grouped, and filters by typing"
  (void
   (run-dialog
    (lambda () (cheat-sheet-pick))
    (lambda (d)
      (define lb (lb-of d))
      (define before (send lb get-number))
      (type! d "paste")
      (check-equal? (send lb get-number) 1)
      (check-equal? (send lb get-string 0) "Paste")
      (check-true (> before 1) "more than one shortcut is listed before filtering")
      (send d on-subwindow-char (tf-of d) (key 'escape))))))

(test-case "Enter in the cheat sheet runs the selected command"
  (check-eq?
   (run-dialog
    (lambda () (cheat-sheet-pick))
    (lambda (d)
      (type! d "select all")
      (send d on-subwindow-char (tf-of d) (key #\return))))
   'select-all))
