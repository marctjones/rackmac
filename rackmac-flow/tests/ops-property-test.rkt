#lang racket/base
;; Property tests of the operations (rackmac#730's "done when"): on generated documents and chains of
;; operations built against them, every operation keeps the document good, its inverse gives the
;; document back exactly, the inverse's inverse redoes it, and undoing a whole chain in reverse gives
;; the first document back.
(require rackunit rackcheck racket/list "../main.rkt" "gen.rkt")

(define config (make-config #:tests 300 #:seed 730))

(test-case "generated documents are good"
  (check-property config (property ([d gen:flow-doc]) (check-equal? (flow-doc-problems d) '()))))

(test-case "each operation: a good document, an exact inverse, a redo"
  (check-property
   config
   (property ([chain (gen:op-chain 1)])
     (define d (first chain))
     (for ([o (in-list (second chain))])
       (define-values (d2 inv) (apply-flow-op d o))
       (check-equal? (flow-doc-problems d2) '() "the operation keeps the document good")
       (define-values (d3 redo) (apply-flow-op d2 inv))
       (check-equal? d3 d "the inverse gives the document back")
       (define-values (d4 _) (apply-flow-op d3 redo))
       (check-equal? d4 d2 "the inverse's inverse redoes the operation")))))

(test-case "a chain of operations undone in reverse gives the first document back"
  (check-property
   (make-config #:tests 200 #:seed 731)
   (property ([chain (gen:op-chain 8)])
     (define-values (end inverses) (apply-flow-ops (first chain) (second chain)))
     (check-equal? (flow-doc-problems end) '())
     (define-values (back _) (apply-flow-ops end (reverse inverses)))
     (check-equal? back (first chain)))))

(test-case "marks and comments never change the text; text edits never change the layers"
  (check-property
   config
   (property ([d gen:flow-doc] [a gen:natural] [b gen:natural])
     (define ls (for*/list ([blk (in-list (flow-text-blocks d))]
                            [o (in-range (add1 (inlines-length (text-block-content blk))))])
                  (cons (node-id blk) o)))
     (unless (null? ls)
       (define x (list-ref ls (modulo a (length ls))))
       (define y (list-ref ls (modulo b (length ls))))
       (define-values (from to) (if (locator<? d y x) (values y x) (values x y)))
       (define-values (d2 _) (apply-flow-op d (flow-op:set-marks d from to 'underline #t)))
       (check-equal? (flow-text d2) (flow-text d))
       (define-values (d3 __) (apply-flow-op d (flow-op:insert-text d from "typed")))
       (check-equal? (flow-doc-annotations d3) (flow-doc-annotations d))
       (check-equal? (string-length (flow-text d3)) (+ 5 (string-length (flow-text d))))))))

(test-case "a locator carried across an insertion still points at the same character"
  (check-property
   config
   (property ([d gen:flow-doc] [a gen:natural] [b gen:natural] [t (gen:map (gen:list (gen:one-of '(#\x #\y)) #:max-length 4) list->string)])
     (define ls (for*/list ([blk (in-list (flow-text-blocks d))]
                            [o (in-range (inlines-length (text-block-content blk)))])
                  (cons (node-id blk) o)))
     (unless (null? ls)
       (define at (list-ref ls (modulo a (length ls))))
       (define watched (list-ref ls (modulo b (length ls))))
       (define o (flow-op:insert-text d at t))
       (define-values (d2 _) (apply-flow-op d o))
       (define moved (flow-map-locator d o watched))
       (define (char-at doc loc)
         (string-ref (inlines-plain (text-block-content (flow-text-block doc (car loc)))) (cdr loc)))
       (when (or (not (equal? (car at) (car watched))) (< (cdr watched) (cdr at)) (> (cdr watched) (cdr at)))
         (check-equal? (char-at d2 moved) (char-at d watched)))))))
