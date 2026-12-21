#lang racket/base
;; How a slide format joins the slide model: a lens over the format's own tree, as rackmac-flow's
;; flow-lens is for flowing text (owner decision D1). get gives the deck and what it cannot show; put,
;; when the format has one, takes the original tree and an edited deck and changes only what the edit
;; touched. A Markdown deck's put writes slide order and deletions back into its text (D5: decks are
;; edited as text; the sorter reorders).
;;
;; Capabilities say which edits put can write back: put, put-order (reorder and delete slides),
;; put-layout, put-text (text inside frames and notes), put-insert (new slides).
(require racket/contract/base "model.rkt" (only-in "../rackmac-flow/main.rkt" flow-loss?))

(provide
 (struct-out slides-view)
 slides-lens?
 (contract-out
  [slides-capabilities (listof symbol?)]
  [make-slides-lens (->* (#:name symbol? #:get (-> any/c slides-view?))
                         (#:put (or/c #f (-> any/c deck? any/c))
                          #:capabilities (listof (apply or/c slides-capabilities)))
                         slides-lens?)]
  [slides-lens-name (-> slides-lens? symbol?)]
  [slides-lens-capabilities (-> slides-lens? (listof symbol?))]
  [slides-lens-can? (-> slides-lens? symbol? boolean?)]
  [slides-lens-get (-> slides-lens? any/c slides-view?)]
  [slides-lens-put (-> slides-lens? any/c deck? any/c)]))

;; deck: the deck. losses: (listof flow-loss), whose node is a slide's id or #f.
(struct slides-view (deck losses) #:transparent
  #:guard (lambda (d l name)
            (unless (deck? d) (raise-argument-error name "deck?" d))
            (unless (and (list? l) (andmap flow-loss? l)) (raise-argument-error name "(listof flow-loss?)" l))
            (values d l)))

(define slides-capabilities '(put put-order put-layout put-text put-insert))

(struct slides-lens (name getter putter capabilities))

(define (make-slides-lens #:name name #:get get #:put [put #f] #:capabilities [caps '()])
  (when (and (not put) (pair? caps))
    (raise-arguments-error 'make-slides-lens "a lens without put can have no put capabilities" "capabilities" caps))
  (slides-lens name get put (if put (cons 'put (remq 'put caps)) '())))

(define (slides-lens-can? l cap) (and (memq cap (slides-lens-capabilities l)) #t))
(define (slides-lens-get l tree) ((slides-lens-getter l) tree))
(define (slides-lens-put l tree d)
  (unless (slides-lens-putter l)
    (raise-arguments-error 'slides-lens-put "this lens has no put" "lens" (slides-lens-name l)))
  ((slides-lens-putter l) tree d))
