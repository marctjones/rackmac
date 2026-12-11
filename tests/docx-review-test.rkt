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
         "../rackmac/panels.rkt" "../rackmac/panel.rkt"
         (only-in "../rackmac/docx-lib.rkt" open-docx [document-text docx-text]))

(define-runtime-path corpus "../rackmac-docx/tests/corpus")
(define redline (build-path corpus "pandoc-redline.docx"))

(define f (make-main-frame))                ; hidden: show is never called
(define (show! b) (set-current-buffer! b) b)
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))

;; A copy of the redline, so Save may write it.
(define (fresh-copy)
  (define p (make-temporary-file "rackmac-review~a.docx"))
  (copy-file redline p #t)
  p)
;; A copy that Word has open: Word's owner file beside it makes the tab read-only.
(define (copy-open-in-word)
  (define p (fresh-copy))
  (define-values (dir name _) (split-path p))
  (define owner (build-path dir (string-append "~$" (path->string name))))
  (call-with-output-file owner #:exists 'truncate (lambda (o) (write-bytes (bytes-append (bytes 3) #"Pat" (make-bytes 8 0)) o)))
  (values p owner))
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
  (check-equal? (car (map toolbar-item-command (car (toolbar-items-for 'docx-mode)))) 'toggle-bold "the Format group is first")
  (check-not-false (memq 'docx-track-changes (cmds 'docx-mode)) "Track Changes (#497) leads the group (tests/docx-track-test.rkt)")
  (check-false (memq 'docx-track-changes (cmds 'docling-mode)))
  (check-not-false (memq 'toggle-comments (cmds 'docx-mode)) "the reviewing pane's button")
  (check-false (memq 'toggle-comments (cmds 'docling-mode)))
  (for ([it (append* (toolbar-items-for 'docx-mode))])
    (check-false (regexp-match? #rx"Review" (command-title (find-command (toolbar-item-command it)))))))

(test-case "Next and Previous Change select each change in order, on a read-only tab, and wrap"
  (define-values (p owner) (copy-open-in-word))
  (define b (open! p))
  (define d (current-document))
  (check-regexp-match #rx"Word has this document open" (send b read-only-reason))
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
  ;; run anyway (a script, the palette's Return): nothing changes on a read-only tab
  (define text0 (send d document-text))
  (run! 'docx-accept-all)
  (run! 'docx-accept-change)
  (check-equal? (send d document-text) text0)
  (check-false (enabled? 'docx-track-changes) "Track Changes is dimmed on a read-only tab")
  (check-false (enabled? 'docx-markup-simple) "Simple Markup waits on #445")
  (check-true (enabled? 'docx-markup-all))
  (kill-buffer! b)
  (delete-file owner) (delete-file p))

(test-case "a .docx opened normally can be reviewed (#526): Accept is on, typing off, Save writes"
  (define p (fresh-copy))
  (define b (open! p))                           ; editing not enabled: typing waits for #448
  (define d (current-document))
  (check-false (send b read-only-reason))
  (check-not-false (send d typing-refusal))
  (send d set-position 0 0)
  (run! 'docx-next-change)
  (check-true (enabled? 'docx-accept-change))
  (check-false (enabled? 'paste) "typing commands stay off")
  (run! 'docx-accept-all)
  (check-true (enabled? 'undo) "Undo is on after an Accept")
  (check-true (enabled? 'save))
  (check-true (save-buffer! b))
  (define reread (open-docx p))
  (check-equal? (docx-text reread #:view 'all) (docx-text reread #:view 'accepted))
  (kill-buffer! b)
  (delete-file p))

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

(define (track-changes-menu)
  (define edit (for/first ([m (send (send f get-menu-bar) get-items)] #:when (equal? (send m get-label) "Edit")) m))
  (send edit on-demand)
  (for/first ([i (send edit get-items)] #:when (and (is-a? i menu%) (equal? (send i get-label) "Track Changes"))) i))

(test-case "Edit > Track Changes: Word's names, on the bar for a Word document only (#528)"
  (define t (show! (new-buffer! "plain.txt" #:mode 'text-mode)))
  (pump)
  (check-false (track-changes-menu) "a group that belongs to .docx tabs is absent elsewhere")
  (kill-buffer! t)
  (define b (open! redline))
  (define sub (track-changes-menu))
  (check-not-false sub)
  (send sub on-demand)
  (define labels (for/list ([i (send sub get-items)] #:unless (is-a? i separator-menu-item%))
                   (regexp-replace #px"(\t.*|  .*)$" (send i get-label) "")))
  (check-equal? labels '("Track Changes" "Next Change" "Previous Change" "Accept" "Reject" "Accept All" "Reject All"
                         "All Markup" "Simple Markup" "No Markup" "Original"))
  (kill-buffer! b))

;; ---- the reviewing pane: the Comments panel's changes (rd-changes-pane) --------------------------

(define (pane) (panel-view-for 'comments))
(define (choose! label) (send (pane) choose-filter! (index-of (send (pane) filter-labels) label)) (pump))
(define (row-cells* r) (row-cells r))
(define (click-row! i)                           ; as a click on the i-th row does
  (define lst (send (pane) get-list))
  (send lst select i #t)
  (send lst command (new control-event% [event-type 'list-box]))
  (pump))

(test-case "the pane lists every change with its kind, quote and author; a filter per author"
  (define b (open! redline))
  (set-panel-shown! 'comments #t)
  (pump)
  (check-equal? (send (pane) filter-labels)
                '("All" "Comments" "Suggestions and changes" "Changes by J. Roe" "Changes by A. Doe"))
  (choose! "Changes by A. Doe")
  (define rows (send (send (pane) get-list) rows))
  (check-equal? (map row-cells* rows) '(("Inserted “arising before the Effective Date”" "A. Doe")))
  (choose! "Suggestions and changes")
  (define kinds (map (lambda (r) (car (regexp-match #rx"^[A-Za-z]+" (car (row-cells r))))) (send (send (pane) get-list) rows)))
  (check-equal? (remove-duplicates kinds) '("Inserted" "Deleted"))
  ;; keyboard and VoiceOver: the rows are a native list and the actions native buttons, read by their text
  (check-true (is-a? (send (pane) get-list) list-box%))
  (kill-buffer! b)
  (set-panel-shown! 'comments #f))

(test-case "clicking a change selects it in the view; moving into a change selects its row; the detail says who, when, colour"
  (define b (open! redline))
  (define d (current-document))
  (set-panel-shown! 'comments #t)
  (pump)
  (choose! "Suggestions and changes")
  (click-row! 1)                                 ; the second change
  (define c (list-ref (docx-changes d) 1))
  (check-equal? (list (send d get-start-position) (send d get-end-position)) (list (change-start c) (change-end c)))
  (check-regexp-match #rx"J. Roe · 2026-10-0[0-9]" (send (pane) detail-text))
  (check-regexp-match #rx"Shown in red[.]" (send (pane) detail-text))
  ;; the other way: the caret into the last change selects its row
  (define lastc (last (docx-changes d)))
  (send d set-position (add1 (change-start lastc)))
  (pump)
  (check-regexp-match #rx"Confidentiality" (car (row-cells (send (pane) selected-row))))
  (kill-buffer! b)
  (set-panel-shown! 'comments #f))

(test-case "Accept All by Author resolves one author's changes as one step; Reject per row works too"
  (define p (fresh-copy))
  (define b (open! p #:editable? #t))
  (define d (current-document))
  (set-panel-shown! 'comments #t)
  (pump)
  (choose! "Changes by J. Roe")
  (click-row! 0)
  (check-true (send (pane) action-enabled? "Accept All by Author"))
  (define before (send d document-text))
  (send (pane) run-action-named! "Accept All by Author")
  (pump)
  (check-equal? (map (lambda (a) (annotation-author a))
                     (filter (lambda (a) (eq? (annotation-kind a) 'suggestion)) (document-annotations b)))
                '("A. Doe") "only A. Doe's change is left")
  (check-false (member "Changes by J. Roe" (send (pane) filter-labels)) "J. Roe has no changes left to filter")
  (check-equal? (send (pane) filter-label) "All" "the filter that went away falls back to All")
  (run! 'undo)
  (check-equal? (send d document-text) before "one undo step puts all of J. Roe's back")
  ;; Reject on a row
  (choose! "Changes by A. Doe")
  (click-row! 0)
  (send (pane) run-action-named! "Reject")
  (pump)
  (check-false (regexp-match? #rx"arising before" (send d document-text)))
  ;; on a read-only tab they are dimmed
  (kill-buffer! b)
  (define-values (q owner) (copy-open-in-word))
  (define r (open! q))
  (choose! "Suggestions and changes")
  (click-row! 0)
  (check-false (send (pane) action-enabled? "Accept All by Author"))
  (check-false (send (pane) action-enabled? "Accept"))
  (kill-buffer! r)
  (set-panel-shown! 'comments #f)
  (delete-file owner) (delete-file q)
  (delete-file p))
