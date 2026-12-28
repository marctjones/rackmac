#lang racket/base
;; Where the person was before each jump, such as a link that was followed, for Go Back and Go Forward (go-back.rkt). What jumps says so itself, with
;; leaving!, right before it does: a caret that is moved, or a tab that is chosen, is no jump.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide
 (contract-out
  ;; view: of the document. path: of its file, or #f. selection and scroll: as the view had them. text: what the document was then, or #f for one that is no
  ;; text. It may change after, and a place in it moves along (go-back.rkt).
  [struct spot ([view view-id?] [path (or/c #f path?)] [selection any/c] [scroll any/c] [text any/c])]
  [leaving! (-> void?)]                              ; keeps the place in the document in front. From any thread
  [spot-now (-> (or/c #f spot?))]
  [place-waits! (-> view-id? any/c void?)]           ; the view is at this place, which its scroll says only in a moment; #f: it does now
  [spots (-> (or/c 'back 'forward) (listof spot?))]  ; the newest first
  ;; On the window's thread: the person has gone one way, past so many, and was here.
  [gone! (-> (or/c 'back 'forward) exact-nonnegative-integer? (or/c #f spot?) void?)]))

(struct spot (view path selection scroll text) #:transparent)
(define most 50)
(define-values (before after) (values '() '()))      ; only the window's thread changes them

;; view -> its place, for a view of a part's own (keep-place! in document-pane.rkt)
(define waiting (hasheqv))
(define (place-waits! view place) (set! waiting (if place (hash-set waiting view place) (hash-remove waiting view))))

(define (spot-now)
  (define w (current-workspace))
  (define view (active-view w))
  (define r (and view (view-record w view)))
  (define v (and r (view-of w view)))
  (define value (and r (document-record-value r)))
  (and v
       (spot view (let ([source (document-record-source r)]) (and (path? source) source)) (view-state-selection v) (hash-ref waiting view (view-state-scroll v)) (and (text? value) (document-text value)))))
(define (leaving!)
  (define here (spot-now))
  (when here
    (void (call-soon (lambda ()
                       (set! before (with here before))
                       (set! after '()))))))
(define (with s all) (cons s (take all (min (sub1 most) (length all)))))

(define (spots way) (if (eq? way 'back) before after))
(define (gone! way past here)
  (define (add all) (if here (with here all) all))
  (if (eq? way 'back)
      (begin (set! before (drop before past)) (set! after (add after)))
      (begin (set! after (drop after past)) (set! before (add before)))))
