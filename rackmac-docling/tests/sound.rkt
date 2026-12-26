#lang racket/base
;; What Docling asks of a document's references when it loads one: each item is named by its place, each reference has an item, and an item is in the children
;; of its parent, once, and of nothing else. -> what is wrong, each in words.
(require racket/list racket/string "../json.rkt" "../tree.rkt")
(provide faults)
(define (faults bytes)
  (define root (jdoc-value (bytes->jdoc bytes)))
  (define items (index root))
  (define wrong '())
  (define (wrong! . words) (set! wrong (cons (string-join (map (lambda (w) (format "~a" w)) words)) wrong)))
  (define parents (make-hash))
  (for* ([(r o) (in-hash items)])
    (unless (equal? (jstring (jref o "self_ref")) r) (wrong! r "is called" (jref o "self_ref")))
    (for ([c (in-list (refs-in o "children"))])
      (when (hash-ref parents c #f) (wrong! c "is twice a child"))
      (hash-set! parents c r)))
  (for ([(c p) (in-hash parents)])
    (cond [(not (hash-ref items c #f)) (wrong! p "has no" c)]
          [(not (equal? (ref-of (jref (hash-ref items c) "parent")) p)) (wrong! c "is in" p "and says" (ref-of (jref (hash-ref items c) "parent")))]))
  (for ([(r o) (in-hash items)] #:unless (or (member r '("#/body" "#/furniture")) (hash-ref parents r #f))) (wrong! r "is nowhere"))
  (let look ([v root])
    (cond [(jobj? v) (define r (ref-of v)) (when (and r (string-prefix? r "#/") (not (hash-ref items r #f))) (wrong! "no item" r)) (for ([f (in-list (jobj-fields v))]) (look (cdr f)))]
          [(list? v) (for-each look v)]))
  (for ([t (in-list (jarray (jref root "tables")))])
    (define data (jref t "data"))
    (define grid (jarray (jref data "grid")))
    (when (pair? grid)
      (unless (and (= (length grid) (jinteger (jref data "num_rows"))) (andmap (lambda (row) (= (length row) (jinteger (jref data "num_cols")))) grid)) (wrong! "grid of" (jref t "self_ref")))))
  (remove-duplicates wrong))
