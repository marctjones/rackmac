#lang rackmac/part
;; Which blocks of a note show as something else, on lines of their own, and as what: a table as cells, and the blocks of code that ask for a chart, a view or a diagram.
;; Each has a key by which its element is still the same one after an edit elsewhere.
(require racket/list rackmac/elements rackmac/markdown "chart.rkt" "diagram.rkt" "table.rkt" "view.rkt")
(provide stands-of)       ; a tree -> (cons block inputs) each, in any order

(define (stands-of doc)
  (define text (md:document-text doc))
  (define blocks (blocks-in (md:document-children doc)))      ; those in a list or a quote too
  (define-values (code others) (partition md:code-block? blocks))
  (define-values (charts not-charts) (partition chart-block? code))
  (define-values (views left) (partition view-block? not-charts))
  (define diagrams (filter cdr (map (lambda (b) (cons b (diagram-of text b))) left)))       ; those that are understood
  (append
   (for/list ([b (in-list charts)] [i (in-naturals)]) (cons b (inputs chart-in-text-type #:key (list 'chart i) #:chart (chart-of text blocks b))))
   (for/list ([b (in-list views)] [i (in-naturals)]) (cons b (inputs view-in-text-type #:key (list 'view i (view-words text b)) #:query (view-words text b) #:index i)))
   (for/list ([d (in-list diagrams)] [i (in-naturals)]) (cons (car d) (inputs diagram-in-text-type #:key (list 'diagram i) #:flowchart (cdr d))))
   (for/list ([b (in-list (filter table-shown? others))] [i (in-naturals)]) (cons b (inputs table-in-text-type #:key (list 'table i) #:number i)))))
