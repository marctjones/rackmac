#lang racket/base
;; What a person chooses in a drawing and takes hold of, in the element of pictures.rkt: the frame round it, the pointer and the keys. The element has the properties
;; things, on-choose, on-put, on-words and on-delete. Lengths here are pixels of the window; a thing's box and ends are in the drawing's units, as rackmac-svg/edit.rkt has them.
;;
;; In the element's data. chosen: a place, or #f. moved: (list place from to), where a drag or the arrows put it, each a box or two ends, until the file was read again.
;; hold: while the mouse is down, (vector x y place grip from moving?), where that was and what it has hold of. later: what forgets that the arrows are to be told.
(require racket/contract/base racket/list racket/match
         (only-in "../rally/rally/main.rkt" call-after)
         (only-in "../rally/rally/draw.rkt" fill-rect! gfx? stroke-rect!)
         (only-in "../rally/rally/element.rkt" element-data element? event-mods event-type event-x event-y has-state? invalidate! key-event-key key-event? pointer-event-button pointer-event-clicks
                  pointer-event? property run-callback!)
         (only-in "../rackmac-slides/main.rkt" rect rect-h rect-w rect-x rect-y) "../rackmac-svg/edit.rkt" "slide-frame.rkt")
;; Where the drawing is: left, top, and how many pixels a unit has.
(define at/c (list/c real? real? (>/c 0)))
(provide
 (contract-out
  [thing-chosen (-> element? (or/c #f place/c))]
  [thing-choose! (-> element? (or/c #f place/c) void?)]                 ; without telling
  [thing-told! (-> element? any)]                                      ; tells at once what the arrows did
  [things-read! (-> element? void?)]                                   ; other things are there, of the file as it is now
  [paint-chosen-thing (-> gfx? element? at/c any)]
  [thing-event (-> element? any/c at/c any/c)]                         ; whether it was for a thing
  [thing-cursor (-> element? real? real? at/c (or/c #f symbol?))]))

(define (its el key [default #f]) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (things el) (property el 'things))
(define (thing-chosen el) (its el 'chosen))
(define (thing-choose! el place)
  (put! el 'chosen place)
  (put! el 'moved #f)
  (invalidate! el '(paint)))
(define (choose! el place)
  (thing-told! el)
  (thing-choose! el place)
  (run-callback! el 'on-choose place))
(define (things-read! el)
  (define moved (its el 'moved))
  ;; what the arrows do now goes on
  (unless (and moved (its el 'later)) (put! el 'moved #f))
  (define place (thing-chosen el))
  (unless (and place (thing-box (things el) place)) (put! el 'chosen #f) (put! el 'moved #f))
  (invalidate! el '(paint)))

;; Its box, or the ends of a line, as they show now; #f for one that cannot be moved.
(define (shape-now el place)
  (define v (things el))
  (match (its el 'moved)
    [(list (== place) _ to) to]
    [_ (and place (thing-movable? v place) (or (thing-ends v place) (thing-box v place)))]))
(define (ends? shape) (pair? (car shape)))
(define (box->rect box at)
  (match-define (list (list left top k) (list l t r b)) (list at box))
  (rect (+ left (* k l)) (+ top (* k t)) (* k (- r l)) (* k (- b t))))
(define (rect->box r at)
  (match-define (list left top k) at)
  (list (/ (- (rect-x r) left) k) (/ (- (rect-y r) top) k) (/ (- (+ (rect-x r) (rect-w r)) left) k) (/ (- (+ (rect-y r) (rect-h r)) top) k)))
(define (end->pixels p at) (match-let ([(list left top k) at]) (cons (+ left (* k (car p))) (+ top (* k (cdr p))))))

;; ---- the frame --------------------------------------------------------------------------------------

(define-values (ink grip-size reach) (values "#1a73e8" 8 5))
(define (paint-chosen-thing g el at)
  (define place (thing-chosen el))
  (define v (things el))
  (define shape (and v place (or (shape-now el place) (thing-box v place))))
  (define (grip x y)
    (define-values (gx gy) (values (- x (/ grip-size 2)) (- y (/ grip-size 2))))
    (fill-rect! g "#ffffff" gx gy grip-size grip-size)
    (stroke-rect! g ink 1.5 gx gy grip-size grip-size))
  (cond
    [(not shape) (void)]
    [(ends? shape) (for ([p (in-list shape)]) (let ([p (end->pixels p at)]) (grip (car p) (cdr p))))]
    [else
     (define r (box->rect shape at))
     (define-values (x y w h) (values (rect-x r) (rect-y r) (rect-w r) (rect-h r)))
     (stroke-rect! g "#ffffff" 3 x y w h)
     (stroke-rect! g ink 1.5 x y w h)
     (when (thing-movable? v place) (for ([its (in-list (frame-grips r (* 4 reach)))]) (grip (second its) (third its))))]))
;; What of the chosen one is there to take hold of: its sides, 0 or 1 for an end, or #f.
(define (grip-at el x y at)
  (define shape (shape-now el (thing-chosen el)))
  (cond [(not shape) #f]
        [(ends? shape) (for/first ([p (in-list shape)] [i (in-naturals)] #:when (let ([p (end->pixels p at)]) (<= (max (abs (- x (car p))) (abs (- y (cdr p)))) (+ reach 1)))) i)]
        [else (grip-under (box->rect shape at) x y reach)]))
(define (under el x y at #:within [within #f])
  (match-define (list left top k) at)
  (thing-at (things el) (/ (- x left) k) (/ (- y top) k) #:within within #:reach (/ reach k)))

;; The shape after so many pixels.
(define (dragged el place shape grip dx dy at ratio?)
  (define k (third at))
  (define (moved p) (cons (+ (car p) (/ dx k)) (+ (cdr p) (/ dy k))))
  (cond [(ends? shape) (for/list ([p (in-list shape)] [i (in-naturals)]) (if (or (null? grip) (eqv? grip i)) (moved p) p))]
        [else (rect->box (box-dragged (box->rect shape at) grip dx dy #:ratio? (or ratio? (thing-form? (things el) place))) at)]))

;; ---- the pointer ------------------------------------------------------------------------------------

(define drag-starts 4)        ; pixels: less is a click
(define (thing-event el e at)
  (define v (things el))
  (define-values (x y) (if (pointer-event? e) (values (event-x e) (event-y e)) (values 0 0)))
  (cond
    [(not v) #f]
    [(key-event? e) (and (eq? (event-type e) 'key-down) (on-key el (key-event-key e) (event-mods e) at))]
    [(not (pointer-event? e)) #f]
    [else
     (case (event-type e)
       [(pointer-down)
        (define chosen (thing-chosen el))
        (define grip (and (eq? (pointer-event-button e) 'left) (grip-at el x y at)))
        (define hit (or (and grip chosen) (under el x y at #:within chosen)))
        (define place (if (and chosen hit (part-of? hit chosen)) chosen hit))
        (cond
          ;; a right click opens the document's menu, which is then about what is there
          [(eq? (pointer-event-button e) 'right) (unless (equal? place chosen) (choose! el place)) #f]
          [(not (eq? (pointer-event-button e) 'left)) #f]
          [(not hit) (when chosen (choose! el #f)) #f]
          [(and (= (pointer-event-clicks e) 2) (not grip))
           (unless (equal? hit chosen) (choose! el hit))
           (put! el 'hold #f)
           (when (thing-words v hit) (run-callback! el 'on-words))
           #t]
          [else (put! el 'hold (vector x y place (or grip '()) (shape-now el place) #f)) #t])]
       [(pointer-move)
        (match (its el 'hold)
          [(vector from-x from-y place grip shape moving?)
           (define-values (dx dy) (values (- x from-x) (- y from-y)))
           (when (and shape (has-state? el 'pressed) (or moving? (> (max (abs dx) (abs dy)) drag-starts)))
             (unless moving?
               (put! el 'hold (vector from-x from-y place grip shape #t))
               (unless (equal? place (thing-chosen el)) (choose! el place)))
             (define from (match (its el 'moved) [(list (== place) from _) from] [_ shape]))
             (put! el 'moved (list place from (dragged el place shape grip dx dy at (memq 'shift (event-mods e)))))
             (invalidate! el '(paint)))
           #t]
          [_ #f])]
       [(pointer-up)
        (match (its el 'hold)
          [(vector _ _ _ grip _ moving?)
           (put! el 'hold #f)
           (cond [moving? (thing-told! el)]
                 [(null? grip) (let ([hit (under el x y at #:within (thing-chosen el))]) (unless (equal? hit (thing-chosen el)) (choose! el hit)))])]
          [_ (void)])
        #f]
       [else #f])]))
(define (part-of? place of) (and (>= (length place) (length of)) (equal? (take place (length of)) of)))

(define (thing-told! el)
  (define later (its el 'later))
  (when later (put! el 'later #f) (later))
  (match (its el 'moved)
    [(list place from to)
     #:when (not (equal? from to))
     ;; what comes next begins where this one ends, also before the file was read again
     (put! el 'moved (list place to to))
     (run-callback! el 'on-put place from to)]
    [_ (void)]))

;; ---- the keys ---------------------------------------------------------------------------------------

;; The arrows move what is chosen, with Shift its right and lower side or a line's second end; Option or Alt for a pixel at a time. It is told once they rest.
(define-values (key-step fine-step rest-ms) (values 6 1 500))
(define (nudge! el dx dy mods at)
  (define place (thing-chosen el))
  (define shape (shape-now el place))
  (when shape
    (define-values (size? step) (values (memq 'shift mods) (if (memq 'alt mods) fine-step key-step)))
    (define grip (cond [(not size?) '()] [(ends? shape) 1] [(zero? dy) '(right)] [else '(bottom)]))
    (define from (match (its el 'moved) [(list (== place) from _) from] [_ shape]))
    (put! el 'moved (list place from (dragged el place shape grip (* step dx) (* step dy) at #f)))
    (invalidate! el '(paint))
    (define later (its el 'later))
    (when later (later))
    (put! el 'later (call-after rest-ms (lambda () (thing-told! el)))))
  #t)
(define (choose-next! el back?)
  (define all (things-places (things el)))
  (define chosen (thing-chosen el))
  (define at (and chosen (index-where all (lambda (p) (part-of? chosen p)))))
  (choose! el (cond [(null? all) #f] [(not at) (if back? (last all) (first all))] [else (list-ref all (modulo ((if back? sub1 add1) at) (length all)))]))
  #t)
(define (on-key el key mods at)
  (define plain? (null? mods))
  (cond
    [(not (thing-chosen el)) (and plain? (eq? key 'enter) (pair? (things-places (things el))) (choose-next! el #f))]
    [(and (memq key '(left right up down)) (andmap (lambda (m) (memq m '(shift alt))) mods))
     (case key [(left) (nudge! el -1 0 mods at)] [(right) (nudge! el 1 0 mods at)] [(up) (nudge! el 0 -1 mods at)] [else (nudge! el 0 1 mods at)])]
    [(and (eq? key 'tab) (or plain? (equal? mods '(shift)))) (choose-next! el (not plain?))]
    [(not plain?) #f]
    [else (case key
            [(escape) (choose! el #f) #t]
            [(enter) (thing-told! el) (when (thing-words (things el) (thing-chosen el)) (run-callback! el 'on-words)) #t]
            [(backspace delete) (thing-told! el) (run-callback! el 'on-delete) #t]
            [else #f])]))

(define (thing-cursor el x y at)
  (define grip (and (things el) (match (its el 'hold) [(vector _ _ _ grip _ moving?) (and moving? grip)] [_ (grip-at el x y at)])))
  (cond [(not grip) (and (things el) (under el x y at) 'default)]
        [(null? grip) 'grabbing]
        [(or (number? grip) (pair? (cdr grip))) 'crosshair]
        [(memq (car grip) '(left right)) 'col-resize]
        [else 'row-resize]))
