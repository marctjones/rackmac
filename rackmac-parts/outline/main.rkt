#lang rackmac/part
;; The outline of a document: every heading, each with those of a deeper level that follow it below it. A part in its place can leave
;; some out, or show them without levels. It is given (level . title) of each heading, and a row's value is its heading's number.
(require rackmac/shell)
(provide start)

(define (start _grants) (provide-service! 'outline outline))

(define (outline headings)
  (define-values (rows _left) (rows-below 0 (for/list ([h (in-list headings)] [n (in-naturals)]) (cons n h))))
  rows)

;; The rows of the headings deeper than the level, up to the first that is not, and the headings from there on.
(define (rows-below level headings)
  (let loop ([headings headings] [rows '()])
    (cond
      [(or (null? headings) (<= (cadr (car headings)) level)) (values (reverse rows) headings)]
      [else
       (define its (car headings))
       (define-values (below after) (rows-below (cadr its) (cdr headings)))
       ;; The key is the title, so that typing above a heading does not make it another.
       (loop after (cons (panel-item (cddr its) (list (cddr its)) (car its) below #t) rows))])))
