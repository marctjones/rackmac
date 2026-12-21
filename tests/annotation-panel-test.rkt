#lang racket/base
;; The Comments panel in the window's right-hand slot (rackmac/annotation-panel.rkt,
;; rackmac/panels.rkt; DESIGN.md §1, Shared foundations item 6), through the real (hidden) window:
;; View > Show Comments shows and hides the slot, Edit > New Comment… comments on the selection,
;; selecting a thread selects its text and the caret selects a thread, the actions, a provider's
;; read-only reason, following the current document, and Save Review as Note beside the file.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/buffer-api.rkt" buffer-substring))
(require "engine-test-language.rkt")
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string racket/path
         "../rackmac/ext/comments/annotation-panel.rkt" "../rackmac/annotations.rkt" "../rackmac/panels.rkt" "../rackmac/ui/panels-gui.rkt"
         "../rackmac/panel.rkt" "../rackmac/frame.rkt" "../rackmac/editor.rkt" "../rackmac/command.rkt"
         "../rackmac/hook.rkt" "../rackmac/settings.rkt" "../rackmac/mode.rkt" "../rackmac/projection.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/document.rkt"
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? replace-range! buffer-length buffer-substring
                  set-buffer-selection! buffer-selection-start buffer-selection-end))

(setting-set! 'author-name "Pat Lee")
(define f (make-main-frame))   ; hidden: show is never called

(define (view) (panel-view-for 'comments))
(define (lst) (send (view) get-list))
(define (enabled? name) (command-enabled? (find-command name)))
(define (checked? name) (command-checked? (find-command name)))

(define dir (make-temporary-file "rackmac-comments~a" 'directory))
(define memo-path (build-path dir "Memo.md"))
(display-to-file "The quick brown fox jumps over the lazy dog.\n" memo-path)
(define memo (open-file! memo-path))
(set-current-buffer! memo)

(test-case "the slot starts hidden and holds no view"
  (check-not-false (main-right-slot))
  (check-false (right-slot-shown?))
  (check-false (memq (main-right-slot) (send (main-body) get-children)))
  (check-false (view))
  (check-false (checked? 'toggle-comments)))

(test-case "View > Show Comments shows the slot beside the document, with the panel's empty state"
  (run-command 'toggle-comments)
  (check-true (right-slot-shown?))
  (check-true (checked? 'toggle-comments))
  (check-eq? (last (send (main-body) get-children)) (main-right-slot) "right of the document area")
  (check-not-false (view))
  (check-equal? (send (lst) row-count) 0)
  (check-regexp-match #rx"No comments yet" (send (lst) get-empty)))

(test-case "New Comment… needs a selection, then comments on it and selects the new thread"
  (set-buffer-selection! 4 4 memo)
  (check-false (enabled? 'new-comment))
  (set-buffer-selection! 4 9 memo)
  (check-true (enabled? 'new-comment))
  (check-equal? (command-asks-for (find-command 'new-comment)) "a comment")
  (call-with-answers '("Is it quick enough?") (lambda () (run-command 'new-comment)))
  (check-equal? (send (lst) row-count) 1)
  (define r (send (view) selected-row))
  (check-not-false r)
  (check-equal? (annotation-text (row-data r)) "Is it quick enough?")
  (check-equal? (row-cells r) '("Is it quick enough?" "Pat Lee"))
  (check-regexp-match #rx"On “quick”" (send (view) detail-text))
  (check-equal? (send (view) note-text) "1 open, 0 resolved or outdated"))

(test-case "a cancelled or empty comment adds nothing"
  (set-buffer-selection! 10 15 memo)
  (call-with-answers '(#f) (lambda () (run-command 'new-comment)))          ; Escape: nothing runs
  (call-with-answers '("   ") (lambda () (run-command 'new-comment)))       ; blank: the body does nothing
  (check-equal? (send (lst) row-count) 1))

(test-case "a thread found or selected in the panel selects its text; the caret selects a thread"
  (set-buffer-selection! 0 0 memo)
  (check-true (send (lst) projection-find! "quick enough"))
  (check-equal? (list (buffer-selection-start memo) (buffer-selection-end memo)) '(4 9))
  (send (view) select-key! #f)
  (set-buffer-selection! 6 6 memo)
  (run-hook 'status-changed)
  (check-not-false (send (view) selected-row) "the caret in commented text selects its thread"))

(test-case "Reply… adds a reply row under the thread; Resolve and Reopen follow the state"
  (send (view) select-key! (annotation-id (car (document-annotations memo))))
  (parameterize ([ask-reply-text (lambda (title) "Yes, it is.")])
    (send (view) run-action-named! "Reply…"))
  (check-equal? (send (lst) row-count) 2)
  (check-equal? (send (lst) projection-text) "Is it quick enough?\tPat Lee\n  Yes, it is.\tPat Lee")
  (check-true (send (view) action-enabled? "Resolve"))
  (check-false (send (view) action-enabled? "Reopen"))
  (send (view) run-action-named! "Resolve")
  (check-equal? (annotation-state (car (document-annotations memo))) 'resolved)
  (check-false (send (view) action-enabled? "Resolve"))
  (check-true (send (view) action-enabled? "Reopen"))
  (check-equal? (cadr (row-cells (send (view) selected-row))) "Pat Lee · Resolved")
  (send (view) run-action-named! "Reopen")
  (check-equal? (annotation-state (car (document-annotations memo))) 'open))

(test-case "Accept and Reject act on an open suggestion only"
  (define s (new-suggestion! memo 10 15 "red" "Warmer."))
  (send (view) select-key! (annotation-id s))
  (check-equal? (car (row-cells (send (view) selected-row))) "Replace “brown” with “red”")
  (check-true (send (view) action-enabled? "Accept"))
  (check-true (send (view) action-enabled? "Reject"))
  (send (view) run-action-named! "Accept")
  (check-equal? (buffer-substring 0 19 memo) "The quick red fox j")
  (check-false (send (view) action-enabled? "Accept"))
  (send (view) select-key! (annotation-id (car (document-annotations memo))))
  (check-false (send (view) action-enabled? "Accept") "a comment is not a suggestion"))

(test-case "Save Review as Note writes beside the file, never over an earlier review"
  (check-true (enabled? 'save-review-as-note))
  (define p1 (save-review-as-note! memo))
  (check-equal? (path->string (file-name-from-path p1)) "Memo — Review.md")
  (check-equal? (path-only p1) (path-only (path->complete-path memo-path)))
  (define text (file->string p1))
  (check-regexp-match #rx"^# Review of Memo\n" text)
  (check-regexp-match #rx"From \\[\\[Memo\\]\\]" text)
  (check-regexp-match #rx"- \\*\\*Comment\\*\\* by Pat Lee" text)
  (check-regexp-match #rx"  - Reply by Pat Lee, [0-9-]+ [0-9:]+: Yes, it is[.]" text)
  (check-regexp-match #rx"[(]accepted[)]: suggested “red”[.]" text)
  (define p2 (save-review-as-note! memo))
  (check-equal? (path->string (file-name-from-path p2)) "Memo — Review 2.md")
  (check-equal? (file->string p1) text "the first review is untouched"))

(test-case "an untitled document's review opens as a new note"
  (define u (new-buffer! "Draft"))
  (set-current-buffer! u)
  (check-true (text-engine-buffer? u) "an untitled document is an engine tab (G2)")
  (replace-range! 0 0 "Untitled words." u)
  (new-comment! u 0 9 "A comment")
  (define r (save-review-as-note! u))
  (check-true (is-a? r object%))
  (check-eq? (current-buffer) r)
  (check-true (send r is-modified?) "the review is unsaved, so closing it asks")
  (check-regexp-match #rx"^# Review of Draft" (buffer-substring 0 (buffer-length r) r))
  (check-regexp-match #rx"Untitled" (buffer-substring 0 (buffer-length r) r) "the quote was read from the engine")
  (set-current-buffer! memo))

(test-case "the panel follows the current document"
  (define other (new-buffer! "Other"))
  (set-current-buffer! other)
  (check-equal? (send (lst) row-count) 0)
  (new-comment! other 0 0 "On nothing")
  (check-equal? (send (lst) row-count) 1)
  (check-equal? (car (row-cells (car (send (lst) rows)))) "On nothing")
  (set-current-buffer! memo)
  (check-equal? (send (lst) row-count) 3 "Memo's comment, its reply, and the suggestion"))

(register-mode! 'comments-test-mode #:parent 'text-mode #:label "Read-only comments")
(engine-test-language! 'comments-test-mode)
(test-case "a provider's read-only reason shows in the panel and turns the changing actions off"
  (define store (make-session-store))
  (register-annotation-provider!
   'comments-test-mode
   (make-annotation-provider #:list (annotation-provider-list store) #:add! (annotation-provider-add! store)
                             #:update! (annotation-provider-update! store)
                             #:editable (lambda (d) "Comments in this format are read-only for now.")))
  (define d (new-engine-buffer! "Contract" #:mode 'comments-test-mode))
  (set-current-buffer! d)
  (replace-range! 0 0 "Clause one." d)
  (session-store-set! store d (list (make-annotation #:id "x1" #:anchor (make-anchor d (cons 0 6)) #:author "Ann"
                                                     #:time 1 #:text "From the file")))
  (check-equal? (send (view) note-text) "Comments in this format are read-only for now.")
  (send (view) select-key! "x1")
  (check-false (send (view) action-enabled? "Reply…"))
  (check-false (send (view) action-enabled? "Resolve"))
  (set-buffer-selection! 0 6 d)
  (check-false (enabled? 'new-comment))
  ;; read-only is not "cannot store": Accept and Reject stay in view, off, the reason above them
  (session-store-set! store d (list (make-annotation #:id "s1" #:anchor (make-anchor d (cons 0 6)) #:author "Ann"
                                                     #:time 1 #:text "" #:kind 'suggestion #:replacement "Term")))
  (send (view) select-key! "s1")
  (for ([label (in-list '("Reply…" "Resolve" "Reopen" "Accept" "Reject"))])
    (check-true (send (view) action-shown? label) label))
  (check-false (send (view) action-enabled? "Accept"))
  (check-false (send (view) action-enabled? "Reject"))
  (check-equal? (send (view) note-text) "Comments in this format are read-only for now.")
  (set-current-buffer! memo))

(test-case "with no document open the panel is empty and New Comment is off"
  (for ([b (in-list (visible-buffers))]) (send b set-shown! #f))
  (check-true (no-document-open?))
  (send (view) refresh!)
  (check-equal? (send (lst) row-count) 0)
  (check-false (enabled? 'new-comment))
  (send memo set-shown! #t)
  (set-current-buffer! memo))

(test-case "hiding the panel hides the slot and disposes the view"
  (run-command 'toggle-comments)
  (check-false (right-slot-shown?))
  (check-false (view))
  (check-false (memq (main-right-slot) (send (main-body) get-children)))
  (check-equal? (shown-panel-names) '()))

;; ---- the kind filter, capabilities, outcomes ------------------------------------------------

(test-case "the filter shows comments, or suggestions and changes, or all"
  (run-command 'toggle-comments)
  (set-current-buffer! memo)
  (define (kinds) (map (lambda (r) (annotation-kind (row-data r))) (send (lst) rows)))
  (check-equal? (send (view) filter-label) "All")
  (check-not-false (memq 'suggestion (kinds)))
  (send (view) choose-filter! 1)
  (check-equal? (remove-duplicates (kinds)) '(comment))
  (send (view) choose-filter! 2)
  (check-equal? (remove-duplicates (kinds)) '(suggestion))
  (send (view) choose-filter! 0))

(test-case "an accepted suggestion says so"
  (define s (findf (lambda (a) (eq? (annotation-kind a) 'suggestion)) (document-annotations memo)))
  (send (view) select-key! (annotation-id s))
  (check-equal? (cadr (row-cells (send (view) selected-row))) "Pat Lee · Accepted"))

(register-mode! 'comments-only-mode #:parent 'text-mode #:label "Comments only")
(engine-test-language! 'comments-only-mode)
(test-case "a format without replies or resolved state: those actions are off, New Comment is on"
  (define store (make-session-store))
  (register-annotation-provider!
   'comments-only-mode
   (make-annotation-provider #:list (annotation-provider-list store) #:add! (annotation-provider-add! store)
                             #:update! (annotation-provider-update! store)
                             #:capabilities (lambda (d) '(add edit delete))))
  (define d (new-engine-buffer! "Docling" #:mode 'comments-only-mode))
  (set-current-buffer! d)
  (replace-range! 0 0 "Item one." d)
  (set-buffer-selection! 0 4 d)
  (check-true (enabled? 'new-comment))
  (run-command 'new-comment "A note")      ; a given value is asked nothing: no answers, no dialog
  (check-equal? (send (lst) row-count) 1)
  (check-false (send (view) action-enabled? "Reply…"))
  (check-false (send (view) action-enabled? "Resolve"))
  ;; the format can never store them, so they are hidden rather than disabled (Track 2's request)
  (check-false (send (view) action-shown? "Reply…"))
  (check-false (send (view) action-shown? "Resolve"))
  (check-false (send (view) action-shown? "Reopen"))
  (check-true (send (view) action-shown? "Save Review as Note"))
  (set-current-buffer! memo)
  (check-true (send (view) action-shown? "Reply…") "back on a format that stores replies")
  (check-true (send (view) action-shown? "Resolve"))
  (run-command 'toggle-comments))

(register-mode! 'comments-model-mode #:parent 'text-mode #:label "Model-owned")
(engine-test-language! 'comments-model-mode)
(test-case "a provider's #:quote gives the text of a locator only it understands"
  (define store (make-session-store))
  (define (quote-of d a) (and (equal? (annotation-id a) "c1") "the Seller"))
  (register-annotation-provider!
   'comments-model-mode
   (make-annotation-provider #:list (annotation-provider-list store) #:add! (annotation-provider-add! store)
                             #:update! (annotation-provider-update! store) #:quote quote-of))
  (define d (new-engine-buffer! "Agreement" #:mode 'comments-model-mode))
  (replace-range! 0 0 "Body." d)
  (define para (cons (cons "p7" 4) (cons "p7" 14)))          ; a .docx's (block-id . offset) pair
  (session-store-set! store d (list (make-annotation #:id "c1" #:anchor (make-anchor d para) #:author "Ann"
                                                     #:time 1 #:kind 'suggestion #:replacement "the Vendor")
                                    (make-annotation #:id "c2" #:anchor (make-anchor d para) #:author "Ann"
                                                     #:time 1 #:text "No quote")))
  (run-command 'toggle-comments)
  (set-current-buffer! d)
  (send (view) select-key! "c1")
  (check-equal? (car (row-cells (send (view) selected-row))) "Replace “the Seller” with “the Vendor”")
  (check-regexp-match #rx"On “the Seller”" (send (view) detail-text))
  (check-equal? (annotation-quote d (cadr (document-annotations d))) #f "#f from the provider: no quote")
  (set-current-buffer! memo)
  (run-command 'toggle-comments))

(test-case "the panel copes with hundreds of items (a negotiated .docx)"
  (define store (make-session-store))
  (register-annotation-provider!
   'comments-test-mode
   (make-annotation-provider #:list (annotation-provider-list store) #:add! (annotation-provider-add! store)
                             #:update! (annotation-provider-update! store)))
  (define d (new-engine-buffer! "Negotiated" #:mode 'comments-test-mode))
  (replace-range! 0 0 (string-append* (for/list ([i 700]) (format "Clause ~a. " i))) d)
  (define n 700)
  (session-store-set!
   store d
   (for/list ([i n])
     (make-annotation #:id i #:anchor (make-anchor d (cons (* i 11) (+ (* i 11) 6))) #:author "Ann" #:time 1
                      #:text (if (even? i) (format "Comment ~a" i) "")
                      #:kind (if (even? i) 'comment 'suggestion)
                      #:replacement (and (odd? i) (format "Term ~a" i)))))
  (run-command 'toggle-comments)
  (define t0 (current-inexact-milliseconds))
  (set-current-buffer! d)
  (define ms (- (current-inexact-milliseconds) t0))
  (check-equal? (send (lst) row-count) n)
  (check-true (< ms 2000) (format "showing ~a items took ~a ms" n ms))
  (send (view) choose-filter! 1)
  (check-equal? (send (lst) row-count) (quotient n 2) "the kind filter: comments only")
  (send (view) choose-filter! 0)
  (check-true (send (lst) projection-find! "Comment 698"))
  (check-equal? (row-key (send (view) selected-row)) 698)
  (send (lst) projection-select-all!)
  (check-equal? (length (string-split (send (lst) projection-selected-text) "\n")) n)
  (set-current-buffer! memo)
  (run-command 'toggle-comments))
