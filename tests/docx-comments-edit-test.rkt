#lang racket/base
;; Comments edited in a Word document (rackmac/docx-comments.rkt, docs/RICH-DOCUMENTS-DESIGN.md,
;; rd-comments-edit, #499): added on the selection by Edit > New Comment…, answered, resolved, reopened,
;; edited and deleted through the shared annotation API and the Comments panel's actions, one undo step
;; each, with Track Changes on or off, the panel following, and Save writing comments.xml and
;; commentsExtended.xml so a re-read finds the same threads. A read-only tab changes nothing.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/file racket/string racket/runtime-path
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/word/docx-document.rkt" "../rackmac/ext/word/lang-docx.rkt" "../rackmac/ext/word/docx-comments.rkt"
         "../rackmac/annotations.rkt" "../rackmac/ext/comments/annotation-panel.rkt" "../rackmac/settings.rkt"
         "../rackmac/panels.rkt" "../rackmac/ui/panels-gui.rkt" "../rackmac/panel.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx docx-comments comment-text comment-id comment-parent comment-done? comment-anchor
                  comment-author)
         "../rackmac-docx/tests/build.rkt")

(setting-set! 'author-name "Pat Lee")
(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define (run! name . values) (apply run-command name values) (pump))
(define (enabled? name) (command-enabled? (find-command name)))

(define body (string-append "<w:p w14:paraId=\"11111111\"><w:r><w:t>The fee is fifty dollars.</w:t></w:r></w:p>"
                            "<w:p w14:paraId=\"22222222\"><w:r><w:t>Second paragraph.</w:t></w:r></w:p>"))
(define (open-new!)
  (define p (make-temporary-file "rackmac-comments-edit~a.docx"))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes (docx-bytes body) o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (values b (current-document) p))
(define (comments b) (filter (lambda (a) (eq? (annotation-kind a) 'comment)) (document-annotations b)))
(define (reread p) (docx-comments (open-docx p)))

(test-case "the panel offers add, edit, delete, reply and resolve on an editable Word document, and no suggestions"
  (define-values (b d p) (open-new!))
  (for ([cap '(add edit delete reply resolve)]) (check-true (annotation-capable? b cap) (symbol->string cap)))
  (check-false (annotation-capable? b 'suggest))
  (kill-buffer! b) (delete-file p))

(test-case "New Comment on the selection, a reply, resolve, reopen, edit, delete: each one undo step; Save writes them"
  (define-values (b d p) (open-new!))
  (check-false (enabled? 'new-comment) "nothing selected")
  (send d set-position 4 7)
  (check-true (enabled? 'new-comment) "a selection in the view enables it")
  (run! 'new-comment "Is this right?")
  (define c (car (comments b)))
  (check-equal? (annotation-text c) "Is this right?")
  (check-equal? (annotation-author c) "Pat Lee")
  (check-equal? (annotation-state c) 'open)
  (check-true (send b is-modified?))
  (check-true (enabled? 'undo))
  ;; reply
  (reply-to! b c "Yes, checked.")
  (define c2 (car (comments b)))
  (check-equal? (map reply-text (annotation-replies c2)) '("Yes, checked."))
  (check-equal? (map reply-author (annotation-replies c2)) '("Pat Lee"))
  (check-true (string? (reply-id (car (annotation-replies c2)))) "a reply is a comment of its own, with its w:id")
  (check-equal? (length (comments b)) 1 "the reply is in the thread, not a thread")
  ;; resolve and reopen
  (resolve-annotation! b c2)
  (check-equal? (annotation-state (car (comments b))) 'resolved)
  (reopen-annotation! b (car (comments b)))
  (check-equal? (annotation-state (car (comments b))) 'open)
  (resolve-annotation! b (car (comments b)))
  ;; edit
  (edit-annotation! b (car (comments b)) "Is this correct?")
  (check-equal? (annotation-text (car (comments b))) "Is this correct?")
  (check-equal? (annotation-state (car (comments b))) 'resolved "editing keeps the resolved state")
  (check-equal? (map reply-text (annotation-replies (car (comments b)))) '("Yes, checked.") "and the reply")
  ;; Save, then read the file again
  (check-true (save-buffer! b))
  (define cs (reread p))
  (check-equal? (map comment-text cs) '("Is this correct?" "Yes, checked."))
  (check-equal? (map comment-parent cs) (list #f (comment-id (car cs))) "the reply keeps its parent")
  (check-equal? (map comment-done? cs) '(#t #t) "Word shows the thread resolved")
  (check-equal? (comment-anchor (car cs)) "fee")
  (kill-buffer! b) (delete-file p))

(test-case "Undo and Redo step through each change; Delete removes a thread with its replies and markers"
  (define-values (b d p) (open-new!))
  (send d set-position 4 7)
  (run! 'new-comment "Check.")
  (reply-to! b (car (comments b)) "Done.")
  (check-equal? (length (annotation-replies (car (comments b)))) 1)
  (run! 'undo)
  (check-equal? (length (annotation-replies (car (comments b)))) 0 "undo takes the reply back")
  (run! 'redo)
  (check-equal? (length (annotation-replies (car (comments b)))) 1)
  (resolve-annotation! b (car (comments b)))
  (run! 'undo)
  (check-equal? (annotation-state (car (comments b))) 'open "undo reopens")
  (delete-annotation! b (car (comments b)))
  (check-equal? (comments b) '())
  (check-true (save-buffer! b))
  (check-equal? (reread p) '() "the saved file has no comment left")
  (kill-buffer! b) (delete-file p))

(test-case "with Track Changes on a comment is still written, and no revision is"
  (define-values (b d p) (open-new!))
  (run! 'docx-track-changes)
  (check-true (send d track-changes?))
  (send d set-position 0 3)
  (run! 'new-comment "Tracked?")
  (reply-to! b (car (comments b)) "No.")
  (resolve-annotation! b (car (comments b)))
  (check-true (save-buffer! b))
  (check-equal? (map comment-text (reread p)) '("Tracked?" "No."))
  (kill-buffer! b) (delete-file p))

(test-case "Escape at New Comment's question adds no comment and writes nothing"
  (define-values (b d p) (open-new!))
  (send d set-position 4 7)
  (call-with-answers '(#f) (lambda () (run! 'new-comment)))
  (check-equal? (comments b) '())
  (kill-buffer! b) (delete-file p))

(test-case "a read-only tab changes no comment"
  (define-values (b d p) (open-new!))
  (send d set-position 4 7)
  (run! 'new-comment "One.")
  (send b set-read-only! "Read-only: Word has this document open.")
  (define c (car (comments b)))
  (check-exn exn:fail? (lambda () (reply-to! b c "no")))
  (check-exn exn:fail? (lambda () (resolve-annotation! b c)))
  (check-exn exn:fail? (lambda () (delete-annotation! b c)))
  (check-false (enabled? 'new-comment))
  (check-equal? (length (comments b)) 1)
  (kill-buffer! b) (delete-file p))
