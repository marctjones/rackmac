#lang racket/base
;; Property tests of the slide model (rackmac#740): every operation's inverse restores the deck exactly,
;; a chain of operations undoes back to the start, and the layout keeps every frame on the page.
(require rackunit rackcheck racket/list
         "../main.rkt" "../../rackmac-flow/main.rkt" "../../rackmac-flow/tests/gen.rkt")

(define (gen:frame id kind)
  (gen:map gen:flow-doc (lambda (d) (frame id kind #f d (hasheq)))))

(define gen:slide-body
  (gen:let ([layout (gen:one-of slide-layouts)]
            [title (gen:frame 1 'title)]
            [bodies (gen:list (gen:frame 0 'body) #:max-length 2)]
            [notes gen:flow-doc])
    (define frames (cons title (for/list ([b (in-list bodies)] [i (in-naturals 2)]) (struct-copy frame b [id i]))))
    (lambda (id) (slide id layout frames notes (hasheq)))))

(define gen:deck
  (gen:let ([makers (gen:list gen:slide-body #:max-length 6)]
            [size (gen:one-of (map cdr deck-sizes))])
    (make-deck (for/list ([m (in-list makers)] [i (in-naturals)]) (m i)) #:size size)))

;; An operation that applies to d, chosen with the random numbers in rs.
(define (pick-op d r1 r2 r3 new-slide)
  (define ss (deck-slides d))
  (define n (length ss))
  (define (nth r) (slide-id (list-ref ss (modulo r n))))
  (cond
    [(or (zero? n) (zero? (modulo r1 5))) (slide-op:insert d (modulo r2 (add1 n)) (new-slide (deck-fresh-id d)))]
    [(= 1 (modulo r1 5)) (slide-op:delete d (nth r2))]
    [(= 2 (modulo r1 5)) (if (> n 1) (slide-op:move d (nth r2) (modulo r3 n)) (slide-op:delete d (nth r2)))]
    [(= 3 (modulo r1 5)) (slide-op:set-layout d (nth r2) (list-ref slide-layouts (modulo r3 (length slide-layouts))))]
    [else
     (define s (deck-slide d (nth r2)))
     (define doc (slide-notes s))
     (slide-op:notes-edit d (slide-id s) (flow-op:set-meta doc 'k (modulo r3 7)))]))

(define gen:r (gen:integer-in 0 1000))

(test-case "every operation's inverse restores the deck"
  (check-property
   (make-config #:tests 300)
   (property ([d gen:deck] [r1 gen:r] [r2 gen:r] [r3 gen:r] [mk gen:slide-body])
     (define o (pick-op d r1 r2 r3 mk))
     (define-values (d2 inv) (apply-slide-op d o))
     (check-true (null? (deck-problems d2)))
     (define-values (d3 _) (apply-slide-op d2 inv))
     (check-equal? d3 d))))

(test-case "a chain of operations undoes back to the start"
  (check-property
   (make-config #:tests 200)
   (property ([d gen:deck] [rs (gen:list (gen:tuple gen:r gen:r gen:r) #:max-length 8)] [mk gen:slide-body])
     (define-values (end invs)
       (for/fold ([d d] [invs '()]) ([r (in-list rs)])
         (define-values (d2 inv) (apply-slide-op d (apply pick-op d (append r (list mk)))))
         (values d2 (cons inv invs))))
     (define-values (back _) (apply-slide-op end (slide-op:sequence invs)))
     (check-equal? back d))))

(test-case "the layout keeps every frame on the page"
  (check-property
   (make-config #:tests 300)
   (property ([d gen:deck])
     (for* ([s (in-list (deck-slides d))] [fr (in-list (place-frames d s))])
       (define r (cdr fr))
       (check-true (and (>= (rect-x r) 0) (>= (rect-y r) 0) (>= (rect-w r) 0) (>= (rect-h r) 0)
                        (<= (+ (rect-x r) (rect-w r)) (deck-width d))
                        (<= (+ (rect-y r) (rect-h r)) (deck-height d)))
                   (format "~a ~a" (slide-layout s) r))))))
