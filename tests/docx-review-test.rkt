#lang racket/base
;; Track Changes for Word documents (rackmac/docx-review.rkt, #498): the toolbar group on .docx tabs only,
;; Edit > Track Changes, Next and Previous Change on a read-only tab, and Accept, Reject, Accept All and
;; Reject All through the core on a tab that is not read-only, with undo, the view, the Outline and the
;; Comments panel following, and Save writing the result.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/file racket/string racket/runtime-path
         "../rackmac/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt"
         "../rackmac/toolbar.rkt" "../rackmac/docx-document.rkt" "../rackmac/docx-view.rkt"
         "../rackmac/lang-docx.rkt" "../rackmac/docx-review.rkt" "../rackmac/lang-docling.rkt"
         "../rackmac/annotations.rkt" "../rackmac/annotation-panel.rkt" "../rackmac/headings.rkt"
         (only-in "../rackmac/docx-lib.rkt" open-docx [document-text docx-text]))

(define-runtime-path corpus "../rackmac-docx/tests/corpus")
(define redline (build-path corpus "pandoc-redline.docx"))

(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))

;; A copy of the redline, so Save may write it.
(define (fresh-copy)
  (define p (make-temporary-file "rackmac-review~a.docx"))
  (copy-file redline p #t)
  p)
(define (open! p #:editable? [editable? #f])
  (define b (parameterize ([docx-editing-enabled editable?]) (open-file! p)))
  (set-current-buffer! b)
  (pump)
  b)
(define (run! name) (run-command name) (pump))
(define (enabled? name) (command-enabled? (find-command name)))
(define (selection d) (substring (send d document-text) (send d get-start-position) (send d get-end-position)))

(test-case "a Track Changes group on Word documents only; not called Review"
  (define (cmds mode) (map toolbar-item-command (append* (toolbar-items-for mode))))
  (for ([c '(docx-previous-change docx-next-change docx-accept-change docx-reject-change docx-markup-menu)])
    (check-not-false (memq c (cmds 'docx-mode)) (format "~a" c))
    (for ([m '(docling-mode markdown-mode text-mode)])
      (check-false (memq c (cmds m)) (format "~a is not on a ~a tab" c m))))
  (check-false (memq 'docx-track-changes (cmds 'docx-mode)) "no dead toggle on the toolbar")
  (for ([it (append* (toolbar-items-for 'docx-mode))])
    (check-false (regexp-match? #rx"Review" (command-title (find-command (toolbar-item-command it)))))))

(test-case "Next and Previous Change select each change in order, on a read-only tab, and wrap"
  (define b (open! redline))
  (define d (current-document))
  (check-not-false (send b read-only-reason) "a .docx opens read-only today")
  (define cs (docx-changes d))
  (check-true (>= (length cs) 4))
  (send d set-position 0 0)
  (check-true (enabled? 'docx-next-change))
  (for ([c (in-list cs)])
    (run! 'docx-next-change)
    (check-equal? (list (send d get-start-position) (send d get-end-position)) (list (change-start c) (change-end c))))
  (run! 'docx-next-change)                       ; past the last: back to the first
  (check-equal? (send d get-start-position) (change-start (first cs)))
  (run! 'docx-previous-change)                   ; before the first: the last
  (check-equal? (send d get-start-position) (change-start (last cs)))
  (run! 'docx-previous-change)
  (check-equal? (send d get-start-position) (change-start (list-ref cs (- (length cs) 2))))
  ;; read-only: nothing that changes the document is on
  (for ([c '(docx-accept-change docx-reject-change docx-accept-all docx-reject-all)])
    (check-false (enabled? c) (format "~a is dimmed on a read-only tab" c)))
  (check-false (enabled? 'docx-track-changes) "Track Changes waits for editing")
  (check-false (enabled? 'docx-markup-simple) "Simple Markup waits on #445")
  (check-true (enabled? 'docx-markup-all))
  (kill-buffer! b))

(test-case "Accept at the caret resolves that change, moves to the next, and Undo puts it back"
  (define p (fresh-copy))
  (define b (open! p #:editable? #t))
  (define d (current-document))
  (check-false (send b read-only-reason))
  (define before (send d document-text))
  (define n (length (docx-changes d)))
  (run! 'docx-next-change)
  (define deleted (selection d))
  (run! 'docx-next-change)                       ; the second change: "fifty thousand dollars ($50,000)", deleted
  (define second-text (selection d))
  (check-regexp-match #rx"fifty" second-text)
  (send d set-position (+ 2 (send d get-start-position)))   ; the caret inside it
  (check-true (enabled? 'docx-accept-change))
  (run! 'docx-accept-change)
  (check-false (regexp-match? #rx"fifty" (send d document-text)) "accepting a deletion removes the text")
  (check-equal? (length (docx-changes d)) (sub1 n))
  (check-not-false (change-at d) "the selection moved on to the next change")
  (check-true (send b is-modified?) "the tab is modified, so Save is on")
  (check-equal? (send b get-text) (send d document-text) "the tab's own text follows")
  (run! 'undo)
  (check-equal? (send d document-text) before "Undo puts the change back")
  (check-equal? (length (docx-changes d)) n)
  (run! 'redo)
  (check-false (regexp-match? #rx"fifty" (send d document-text)))
  (kill-buffer! b)
  (delete-file p))

(test-case "Reject of an insertion removes it; Accept All and Reject All leave no change; Save writes it"
  (define p (fresh-copy))
  (define b (open! p #:editable? #t))
  (define d (current-document))
  (send d set-position 0 0)
  (run! 'docx-next-change)                       ; "one hundred thousand dollars ($100,000)", inserted
  (check-regexp-match #rx"one hundred" (selection d))
  (run! 'docx-reject-change)
  (check-false (regexp-match? #rx"one hundred" (send d document-text)) "rejecting an insertion removes it")
  (check-true (enabled? 'docx-accept-all))
  (run! 'docx-accept-all)
  (check-equal? (docx-changes d) '())
  (check-false (enabled? 'docx-next-change) "nothing to move to")
  (check-false (enabled? 'docx-accept-all))
  (save-buffer! b)
  (check-false (send b is-modified?))
  (define reread (open-docx p))
  (check-equal? (docx-text reread #:view 'all) (docx-text reread #:view 'accepted) "the saved file has no tracked change")
  (check-false (regexp-match? #rx"one hundred|fifty thousand" (docx-text reread)))
  (kill-buffer! b)
  ;; Reject All on a fresh copy reads as the original
  (define q (fresh-copy))
  (define b2 (open! q #:editable? #t))
  (define d2 (current-document))
  (run! 'docx-reject-all)
  (check-equal? (docx-changes d2) '())
  (check-regexp-match #rx"fifty thousand" (send d2 document-text))
  ;; (the resolved text ends with the last paragraph's newline, which the view's text does not have)
  (check-equal? (send d2 document-text) (string-trim (docx-text (open-docx redline) #:view 'original) "\n" #:left? #f))
  (kill-buffer! b2)
  (delete-file p) (delete-file q))

(test-case "the Comments panel's Accept resolves a change through the core, and the view and Outline follow"
  (define p (fresh-copy))
  (define b (open! p #:editable? #t))
  (define d (current-document))
  (define v (main-document-view))
  (define sugg (findf (lambda (a) (eq? (annotation-kind a) 'suggestion)) (document-annotations b)))
  (check-true (can-accept? b sugg))
  (accept-suggestion! b sugg)
  (pump)
  (check-equal? (length (filter (lambda (a) (eq? (annotation-kind a) 'suggestion)) (document-annotations b)))
                (length (docx-changes d)) "the panel lists the changes left")
  (check-equal? (storage-string v) (send d document-text) "the view shows the document as it is now")
  (check-equal? (map doc-heading-text (buffer-headings b)) '("Settlement Term Sheet"))
  (define rej (findf (lambda (a) (eq? (annotation-kind a) 'suggestion)) (document-annotations b)))
  (reject-suggestion! b rej)
  (pump)
  (check-equal? (storage-string v) (send d document-text))
  (kill-buffer! b)
  (delete-file p))

(test-case "Edit > Track Changes: Word's names, dimmed outside a Word document"
  (define edit (for/first ([m (send (send f get-menu-bar) get-items)] #:when (equal? (send m get-label) "Edit")) m))
  (send edit on-demand)
  (define sub (for/first ([i (send edit get-items)] #:when (and (is-a? i menu%) (equal? (send i get-label) "Track Changes"))) i))
  (check-not-false sub)
  (send sub on-demand)
  (define labels (for/list ([i (send sub get-items)] #:unless (is-a? i separator-menu-item%))
                   (regexp-replace #px"(\t.*|  .*)$" (send i get-label) "")))
  (check-equal? labels '("Next Change" "Previous Change" "Accept" "Reject" "Accept All" "Reject All"
                         "All Markup" "Simple Markup" "No Markup" "Original")))
