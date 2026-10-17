#lang racket/base
;; What a reader of a body sees, without how its XML happened to be split: the comparison view
;; behind compare's property (accept-all of a redline reads as the revised document, reject-all as
;; the original) and the revision tests.
;;
;; A paragraph is its properties (canonical w:pPr without the mark's run properties) and its text
;; as runs of (canonical w:rPr . text), adjacent runs with equal properties merged. Hyperlinks and
;; other containers are flattened; zero-width islands (bookmarks, comment ranges) are dropped;
;; drawings and note references show as one placeholder character each. Tables are rows of cells
;; of normalized blocks; their properties are not compared. A revision still in the body shows as
;; (rev kind ...), so a test that expected none fails visibly.
(require racket/list racket/string "xml.rkt" "model.rkt")
(provide normalize-blocks object-placeholder note-placeholder)

(define object-placeholder (string (integer->char #xFFFC)))
(define note-placeholder (string (integer->char #x2020)))

(define (props-key e #:drop [drop '()])
  (if e
      (let ([kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) drop)))) (x-kids e))])
        (if (null? (filter x? kids)) '() (cddr (canonical (struct-copy x e [attrs '()] [kids kids])))))
      '()))

(define (item-key it)
  (cond
    [(and (x? it) (memq (x-name it) '(w:drawing w:pict w:object))) object-placeholder]
    [(and (x? it) (memq (x-name it) '(w:footnoteReference w:endnoteReference))) note-placeholder]
    [else (item-text it)]))

(define (inline-pieces kids)
  (append*
   (for/list ([i (in-list kids)])
     (cond
       [(run? i)
        (define key (props-key (run-rpr i) #:drop '(w:rPrChange)))
        (list (cons key (string-append* (map item-key (run-items i)))))]
       [(rev? i) (list (list 'rev (rev-kind i) (merge (inline-pieces (rev-kids i)))))]
       [(wrap? i) (inline-pieces (wrap-kids i))]
       [else '()]))))

(define (merge pieces)
  (let loop ([ps pieces] [acc '()])
    (cond
      [(null? ps) (reverse acc)]
      [(and (pair? (car ps)) (string? (cdr (car ps))) (string=? (cdr (car ps)) "")) (loop (cdr ps) acc)]
      [(and (pair? acc) (pair? (car acc)) (string? (cdr (car acc)))
            (pair? (car ps)) (string? (cdr (car ps))) (equal? (car (car acc)) (car (car ps))))
       (loop (cdr ps) (cons (cons (car (car acc)) (string-append (cdr (car acc)) (cdr (car ps)))) (cdr acc)))]
      [else (loop (cdr ps) (cons (car ps) acc))])))

(define (normalize-blocks bs)
  (filter values
          (for/list ([b (in-list bs)])
            (cond
              [(para? b) (list 'p (props-key (para-ppr b) #:drop '(w:rPr)) (merge (inline-pieces (para-kids b))))]
              [(tbl? b)
               (cons 't (for/list ([r (in-list (tbl-kids b))] #:when (row? r))
                          (cons 'r (for/list ([c (in-list (row-kids r))] #:when (cell? c))
                                     (normalize-blocks (cell-kids c))))))]
              [else #f]))))
