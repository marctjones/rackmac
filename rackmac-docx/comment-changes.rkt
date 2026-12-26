#lang racket/base
;; The comments of a changed text back into the document (docs/WORD-PROCESSOR.md, step 6), for write.rkt. A text says of each comment who made
;; it, when, its words, which one it answers and whether it is resolved (text.rkt); what differs from the document is done with the operations of
;; comment-ops.rkt. A comment whose words in the text are all gone is gone too, as in Word.
(require racket/contract/base racket/list racket/string "comment-ops.rkt" "comments.rkt" "model.rkt" "ops.rkt" (submod "ops.rkt" internals))
(provide (contract-out
          ;; place: gives where it is, (cons from to), each (cons paragraph-id offset). said: (list author time words parent done?).
          [struct comment-wanted ([id string?] [place (-> pair?)] [said (list/c any/c any/c string? (or/c #f string?) boolean?)])]
          ;; before: the ids of the comments that the text showed when it was read. One that it could not show is left alone.
          [with-comments (-> docx? (listof string?) (listof comment-wanted?) docx?)]))

(struct comment-wanted (id place said))

(define (done d operation . arguments)
  (define-values (st _changes) (apply operation (make-edit-state d) arguments))
  (edit-state-docx st))
(define (named d id) (findf (lambda (c) (equal? (comment-id c) id)) (docx-comments d)))

(define (with-comments d before all)
  (define-values (author time words parent done?)
    (let ([of (lambda (n) (lambda (c) (list-ref (comment-wanted-said c) n)))]) (values (of 0) (of 1) (of 2) (of 3) (of 4))))
  (define kept (map comment-wanted-id all))
  ;; the answers to one that is deleted go with it
  (define d1
    (for/fold ([d d]) ([id (in-list before)] #:unless (member id kept))
      (if (named d id) (done d plain-delete-comment id) d)))
  ;; An answer comes after what it answers, and answers of one comment in the order of their times.
  (define-values (old new) (partition (lambda (c) (named d1 (comment-wanted-id c))) all))
  (define-values (tops answers) (partition (lambda (c) (not (parent c))) (sort new string<? #:key (lambda (c) (or (time c) "")))))
  ;; ids: of the text -> of the document
  (define-values (d2 ids)
    (for/fold ([d d1] [ids (for/hash ([c (in-list old)]) (values (comment-wanted-id c) (comment-wanted-id c)))]) ([c (in-list (append tops answers))])
      (define who (or (author c) "Author"))
      (define when (or (time c) (now-string)))
      (define to (and (parent c) (hash-ref ids (parent c) #f)))
      (define after
        (if to
            (done d plain-reply-to-comment to (words c) who (initials-of who) when)
            (done d plain-add-comment ((comment-wanted-place c)) (words c) who (initials-of who) when)))
      (values after (hash-set ids (comment-wanted-id c) (comment-id (last (docx-comments after)))))))
  (define d3
    (for/fold ([d d2]) ([c (in-list old)] #:unless (equal? (string-trim (words c)) (comment-text (named d2 (comment-wanted-id c)))))
      (done d plain-edit-comment (comment-wanted-id c) (words c))))
  ;; a whole thread is resolved or open
  (for/fold ([d d3]) ([c (in-list all)] #:unless (parent c))
    (done d plain-set-comment-done (hash-ref ids (comment-wanted-id c)) (done? c))))
