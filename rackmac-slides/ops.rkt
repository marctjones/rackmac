#lang racket/base
;; Editing a deck (rackmac#740): operations as values whose application returns the deck and an exact
;; inverse, as rackmac-flow's do. Text inside a frame or the notes is edited with a rackmac-flow
;; operation wrapped in frame-edit or notes-edit, so the undo of a text edit is the flow inverse,
;; wrapped the same way.
;;
;; The sorter reorders and deletes with these; a source-first format (Markdown) puts the new order back
;; into its text through its lens.
(require racket/list racket/match racket/contract/base "model.rkt" "../rackmac-flow/main.rkt")

(provide
 (contract-out
  [slide-op? (-> any/c boolean?)]
  [apply-slide-op (-> deck? slide-op? (values deck? slide-op?))]
  [slide-op:insert (-> deck? exact-nonnegative-integer? slide? slide-op?)]
  [slide-op:delete (-> deck? exact-nonnegative-integer? slide-op?)]
  [slide-op:move (-> deck? exact-nonnegative-integer? exact-nonnegative-integer? slide-op?)]
  [slide-op:set-layout (-> deck? exact-nonnegative-integer? symbol? slide-op?)]
  [slide-op:frame-edit (-> deck? exact-nonnegative-integer? exact-nonnegative-integer? flow-op? slide-op?)]
  [slide-op:notes-edit (-> deck? exact-nonnegative-integer? flow-op? slide-op?)]
  [slide-op:sequence (-> (listof slide-op?) slide-op?)]))

(struct insert-op (index slide) #:transparent)
(struct delete-op (id) #:transparent)
(struct move-op (id index) #:transparent)        ; index among the other slides
(struct layout-op (id layout) #:transparent)
(struct frame-op (id frame op) #:transparent)
(struct notes-op (id op) #:transparent)
(struct seq-op (ops) #:transparent)

(define (slide-op? v)
  (or (insert-op? v) (delete-op? v) (move-op? v) (layout-op? v) (frame-op? v) (notes-op? v) (seq-op? v)))

(define (set-slides d ss) (struct-copy deck d [slides ss]))
(define (insert-at xs i x) (let-values ([(a b) (split-at xs i)]) (append a (list x) b)))
(define (index-of* d id)
  (or (deck-slide-index d id) (raise-arguments-error 'apply-slide-op "no slide has this id" "id" id)))
(define (update-slide d id f)
  (define i (index-of* d id))
  (set-slides d (list-set (deck-slides d) i (f (list-ref (deck-slides d) i)))))

(define (apply-slide-op d o)
  (match o
    [(insert-op i s)
     (when (deck-slide d (slide-id s)) (raise-arguments-error 'apply-slide-op "the slide's id is in the deck" "id" (slide-id s)))
     (values (set-slides d (insert-at (deck-slides d) i s)) (delete-op (slide-id s)))]
    [(delete-op id)
     (define i (index-of* d id))
     (values (set-slides d (append (take (deck-slides d) i) (drop (deck-slides d) (add1 i))))
             (insert-op i (list-ref (deck-slides d) i)))]
    [(move-op id j)
     (define i (index-of* d id))
     (define s (list-ref (deck-slides d) i))
     (define rest (append (take (deck-slides d) i) (drop (deck-slides d) (add1 i))))
     (values (set-slides d (insert-at rest j s)) (move-op id i))]
    [(layout-op id layout)
     (define old (slide-layout (deck-slide d id)))
     (values (update-slide d id (lambda (s) (struct-copy slide s [layout layout]))) (layout-op id old))]
    [(frame-op id fid fo)
     (define inv #f)
     (define d* (update-slide d id
                  (lambda (s)
                    (struct-copy slide s
                      [frames (for/list ([f (in-list (slide-frames s))])
                                (cond [(= (frame-id f) fid)
                                       (define-values (c i) (apply-flow-op (frame-content f) fo))
                                       (set! inv i)
                                       (struct-copy frame f [content c])]
                                      [else f]))]))))
     (unless inv (raise-arguments-error 'apply-slide-op "no frame has this id" "frame" fid))
     (values d* (frame-op id fid inv))]
    [(notes-op id fo)
     (define inv #f)
     (define d* (update-slide d id (lambda (s)
                                     (define-values (n i) (apply-flow-op (slide-notes s) fo))
                                     (set! inv i)
                                     (struct-copy slide s [notes n]))))
     (values d* (notes-op id inv))]
    [(seq-op ops)
     (define-values (d* invs)
       (for/fold ([d d] [invs '()]) ([o (in-list ops)])
         (define-values (d2 i) (apply-slide-op d o))
         (values d2 (cons i invs))))
     (values d* (seq-op invs))]))

(define (slide-op:insert d i s)
  (unless (<= i (length (deck-slides d))) (raise-arguments-error 'slide-op:insert "index past the end" "index" i))
  (when (deck-slide d (slide-id s)) (raise-arguments-error 'slide-op:insert "the slide's id is in the deck; take one from deck-fresh-id"))
  (insert-op i s))
(define (slide-op:delete d id) (index-of* d id) (delete-op id))
(define (slide-op:move d id j)
  (index-of* d id)
  (unless (< j (length (deck-slides d))) (raise-arguments-error 'slide-op:move "index past the end" "index" j))
  (move-op id j))
(define (slide-op:set-layout d id layout)
  (index-of* d id)
  (unless (memq layout slide-layouts) (raise-arguments-error 'slide-op:set-layout "not one of slide-layouts" "layout" layout))
  (layout-op id layout))
(define (slide-op:frame-edit d id fid fo) (index-of* d id) (frame-op id fid fo))
(define (slide-op:notes-edit d id fo) (index-of* d id) (notes-op id fo))
(define (slide-op:sequence ops) (seq-op ops))

(module+ test
  (require rackunit)
  (define (s id t) (slide id 'title-content
                          (list (frame 1 'title #f (make-flow-doc (list (para 1 (hasheq) 'body (list (run t no-marks))))) (hasheq)))
                          empty-flow-doc (hasheq)))
  (define d (make-deck (list (s 1 "A") (s 2 "B") (s 3 "C"))))
  (define (titles d) (map slide-title (deck-slides d)))
  (define (round o)
    (define-values (d2 inv) (apply-slide-op d o))
    (define-values (d3 _) (apply-slide-op d2 inv))
    (check-equal? d3 d)
    d2)
  (check-equal? (titles (round (slide-op:move d 1 2))) '("B" "C" "A"))
  (check-equal? (titles (round (slide-op:delete d 2))) '("A" "C"))
  (check-equal? (titles (round (slide-op:insert d 0 (s 9 "Z")))) '("Z" "A" "B" "C"))
  (check-equal? (titles (round (slide-op:frame-edit d 1 1 (flow-op:insert-text (frame-content (car (slide-frames (deck-slide d 1)))) '(1 . 1) "!"))))
                '("A!" "B" "C"))
  (check-equal? (slide-layout (deck-slide (round (slide-op:set-layout d 3 'section)) 3)) 'section))
