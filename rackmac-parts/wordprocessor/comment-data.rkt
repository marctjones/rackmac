#lang rackmac/part
;; The comments of a .docx document as its properties say them (rackmac-docx/text.rkt): the key is (comment . id), and the value who made it, when,
;; its words, which one it answers and whether it is resolved.
(require racket/list rackmac/text)
(provide comments-of thread-of (struct-out comment) comment-value resolved?)

;; from, to: from the start of its first range to the end of its last. parent: the id of the comment that it answers, or #f.
(struct comment (id from to author time words parent done?))
(define (comment-value author time words parent done?) (list author time words parent done?))
(define (resolved? value) (fifth value))

;; In no order.
(define (comments-of document)
  (define by-id
    (for/fold ([h (hash)]) ([p (in-list (property-set->list (document-properties document)))] #:when (and (pair? (third p)) (eq? (car (third p)) 'comment)))
      (define id (cdr (third p)))
      (define before (hash-ref h id #f))
      (hash-set h id (apply comment id (if before (min (comment-from before) (first p)) (first p)) (if before (max (comment-to before) (second p)) (second p)) (fourth p)))))
  (define (top id) (let ([c (hash-ref by-id id #f)]) (if (and c (comment-parent c) (hash-ref by-id (comment-parent c) #f)) (top (comment-parent c)) id)))
  ;; an answer to an answer counts as one to the first, as Word has it; one whose comment is not there stands by itself
  (for/list ([c (in-hash-values by-id)])
    (define its (top (comment-id c)))
    (comment (comment-id c) (comment-from c) (comment-to c) (comment-author c) (comment-time c) (comment-words c) (and (not (equal? its (comment-id c))) its) (comment-done? c))))

;; A comment and what answers it, the oldest first.
(define (thread-of all c)
  (define top (or (comment-parent c) (comment-id c)))
  (append (filter (lambda (o) (equal? (comment-id o) top)) all)
          (sort (filter (lambda (o) (equal? (comment-parent o) top)) all) string<? #:key (lambda (o) (or (comment-time o) "")))))
