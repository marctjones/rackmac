#lang racket/base
;; Which tasks wait for others (docs/OUTLINE-FORMAT.md, 5: `after ^draft`, `after [[Lease#Budget]]`). One waits as long as what it names is open or in progress:
;; the task with that id, the heading that is a task, or any task under that heading. What is named and is not there holds nobody up.
(require racket/contract/base racket/list racket/string "../rackmac-markdown/outline.rkt" "note-links.rkt")
(provide (contract-out
          ;; tasks: those of each note that are open or in progress. What it gives is asked with a note's file and one of its tasks, for the titles of what that waits for.
          [waiting (-> note-index? (listof (cons/c path? (listof outline-item?))) (-> path? outline-item? (listof string?)))]))

(define (same? a b) (string=? (string-foldcase (string-normalize-spaces a)) (string-foldcase (string-normalize-spaces b))))
(define (title-of t) (item-line-title-text (outline-item-item t)))
(define (heading? t) (eq? (item-line-form (outline-item-item t)) 'heading))

(define (waiting index tasks)
  (define by-note (for/hash ([p (in-list tasks)]) (values (car p) (cdr p))))       ; once, not for each task
  (lambda (path item) (waits-of index by-note path item)))
(define (waits-of index by-note path item)
  (define (others path) (remq item (hash-ref by-note path '())))
  (define (with-id id its) (for/list ([t (in-list its)] #:when (equal? id (item-line-field-value (outline-item-item t) 'id))) (title-of t)))
  (define (under heading its)
    (cond [(findf (lambda (t) (and (heading? t) (same? (title-of t) heading))) its) => (lambda (t) (list (title-of t)))]
          [(ormap (lambda (t) (ormap (lambda (s) (same? s heading)) (outline-item-sections t))) its) (list heading)]
          [else '()]))
  (remove-duplicates
   (append*
    (for/list ([f (in-list (item-line-fields-named (outline-item-item item) 'after))])
      (define ref (field-value f))
      (case (task-ref-kind ref)
        [(id) (with-id (task-ref-target ref) (others path))]
        [else
         (define links (links-in (string-append "[[" (task-ref-target ref) "]]") path))
         (define link (and (pair? links) (first links)))
         (define heading (and link (note-link-heading link)))
         (define note (and link (if (note-link-path link) (link-note index link) path)))
         (cond [(not (and heading note)) '()]
               [(string-prefix? heading "^") (with-id (substring heading 1) (others note))]
               [else (under heading (others note))])])))))
