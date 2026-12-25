#lang racket/base
;; What a person chooses in a drawing and takes hold of, in the element of pictures.rkt: the frames round it, the pointer and the keys. The element has the properties
;; things, on-choose, on-put, on-words and on-delete. Lengths here are pixels of the window; a thing's box and ends are in the drawing's units, as rackmac-svg/edit.rkt has them.
;;
;; In the element's data. chosen: places, in the order they were chosen in. moved: (list places froms tos), where a drag or the arrows put them, each a box or two ends, until the
;; file was read again. hold: while the mouse is down, a held or a band. guides: lines that show what a drag has come to, and onto: the place that a line's end would be attached to.
;; later: what forgets that the arrows are to be told.
(require racket/contract/base racket/list racket/match
         (only-in "../rally/rally/main.rkt" call-after)
         (only-in "../rally/rally/draw.rkt" fill-rect! gfx? stroke-rect!)
         (only-in "../rally/rally/element.rkt" element-data element? event-mods event-type event-x event-y has-state? invalidate! key-event-key key-event? pointer-event-button pointer-event-clicks
                  pointer-event? property run-callback!)
         (only-in "../rackmac-slides/main.rkt" rect rect-h rect-w rect-x rect-y) "../rackmac-svg/edit.rkt" "slide-frame.rkt" "snap.rkt")
;; Where the drawing is: left, top, and how many pixels a unit has.
(define at/c (list/c real? real? (>/c 0)))
(provide
 (contract-out
  [things-chosen (-> element? (listof place/c))]
  [things-choose! (-> element? (listof place/c) void?)]                 ; without telling
  [things-choose-all! (-> element? void?)]
  [things-told! (-> element? any)]                                      ; tells at once what the arrows did
  [things-read! (-> element? void?)]                                   ; other things are there, of the file as it is now
  [paint-chosen-things (-> gfx? element? at/c any)]
  ;; Whether it was for a thing. pans?: whether a drag beside all things moves the drawing in its pane; else it chooses what it goes round, as it does with Shift.
  [thing-event (-> element? any/c at/c any/c any/c)]
  [thing-cursor (-> element? real? real? at/c (or/c #f symbol?))]))

(struct held (x y places grip froms moving? again?))      ; again?: with Shift, so that a click adds it or lets it go
(struct band (x y to-x to-y before))                 ; before: the places that stay chosen

(define (its el key [default #f]) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (things el) (property el 'things))
(define (things-chosen el) (its el 'chosen '()))
(define (things-choose! el places)
  (put! el 'chosen places)
  (put! el 'moved #f)
  (invalidate! el '(paint)))
(define (choose! el places)
  (things-told! el)
  (things-choose! el places)
  (run-callback! el 'on-choose places))
(define (things-choose-all! el) (choose! el (things-places (things el))))
(define (things-read! el)
  (define moved (its el 'moved))
  ;; what the arrows do now goes on
  (unless (and moved (its el 'later)) (put! el 'moved #f))
  (define there (filter (lambda (p) (thing-box (things el) p)) (things-chosen el)))
  (unless (equal? there (things-chosen el)) (put! el 'chosen there) (put! el 'moved #f))
  (invalidate! el '(paint)))

;; Of each its box, or the ends of a line, as they show now; #f when one of them cannot be moved, or for none.
(define (shapes-now el places)
  (define v (things el))
  (match (its el 'moved)
    [(list (== places) _ tos) tos]
    [_ (and (pair? places) (andmap (lambda (p) (thing-movable? v p)) places) (map (lambda (p) (or (thing-ends v p) (thing-box v p))) places))]))
(define (one el) (let ([all (things-chosen el)]) (and (pair? all) (null? (cdr all)) (car all))))
(define (box-of shape) (if (ends? shape) (match-let ([(list (cons a b) (cons c d)) shape]) (list (min a c) (min b d) (max a c) (max b d))) shape))
(define (around boxes) (list (apply min (map first boxes)) (apply min (map second boxes)) (apply max (map third boxes)) (apply max (map fourth boxes))))
(define (ends? shape) (pair? (car shape)))
(define (box->rect box at)
  (match-define (list (list left top k) (list l t r b)) (list at box))
  (rect (+ left (* k l)) (+ top (* k t)) (* k (- r l)) (* k (- b t))))
(define (rect->box r at)
  (match-define (list left top k) at)
  (list (/ (- (rect-x r) left) k) (/ (- (rect-y r) top) k) (/ (- (+ (rect-x r) (rect-w r)) left) k) (/ (- (+ (rect-y r) (rect-h r)) top) k)))
(define (end->pixels p at) (match-let ([(list left top k) at]) (cons (+ left (* k (car p))) (+ top (* k (cdr p))))))


;; ---- the frames -------------------------------------------------------------------------------------

(define-values (ink guide-ink grip-size reach) (values "#1a73e8" "#d93025" 8 5))
(define (paint-chosen-things g el at)
  (define places (things-chosen el))
  (define v (things el))
  (define shapes (and v (or (shapes-now el places) (filter values (map (lambda (p) (thing-box v p)) places)))))
  (define alone (and v (one el)))
  (define (grip x y)
    (define-values (gx gy) (values (- x (/ grip-size 2)) (- y (/ grip-size 2))))
    (fill-rect! g "#ffffff" gx gy grip-size grip-size)
    (stroke-rect! g ink 1.5 gx gy grip-size grip-size))
  (define (frame box [width 1.5])
    (define r (box->rect box at))
    (define-values (x y w h) (values (rect-x r) (rect-y r) (rect-w r) (rect-h r)))
    (stroke-rect! g "#ffffff" (* 2 width) x y w h)
    (stroke-rect! g ink width x y w h))
  (define onto (and v (its el 'onto) (thing-box v (its el 'onto))))
  (when onto (frame onto 3))
  (for ([shape (in-list (or shapes '()))])
    (cond
      [(ends? shape) (for ([p (in-list shape)]) (let ([p (end->pixels p at)]) (grip (car p) (cdr p))))]
      [else
       (frame shape)
       (when (and alone (thing-movable? v alone)) (for ([its (in-list (frame-grips (box->rect shape at) (* 4 reach)))]) (grip (second its) (third its))))]))
  (for ([l (in-list (its el 'guides '()))])
    (define r (box->rect l at))
    (fill-rect! g guide-ink (rect-x r) (rect-y r) (max 1 (rect-w r)) (max 1 (rect-h r))))
  (match (its el 'hold)
    [(band x y to-x to-y _) (stroke-rect! g ink 1 (min x to-x) (min y to-y) (abs (- to-x x)) (abs (- to-y y)))]
    [_ (void)]))
;; What of the chosen one is there to take hold of: its sides, 0 or 1 for an end, or #f.
(define (grip-at el x y at)
  (define shapes (and (one el) (shapes-now el (things-chosen el))))
  (define shape (and shapes (car shapes)))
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


;; Where a drag puts them, and what it has come to: the shapes, the guides, and what an end would be attached to. free?: as the pointer says and no other place.
(define near 6)       ; pixels
(define most-near 400)       ; so many others are looked at
(define (dragged-to el places froms grip dx dy at ratio? free?)
  (define v (things el))
  (define k (third at))
  (define (by dx dy) (for/list ([p (in-list places)] [from (in-list froms)]) (dragged el p from grip dx dy at ratio?)))
  (define tos (by dx dy))
  (define alone (and (null? (cdr places)) (car places)))
  (define end (and (number? grip) (list-ref (car tos) grip)))
  (define onto (and end (thing-to-attach v alone end (list-ref (car tos) (- 1 grip)))))
  (define others
    (if (or free? onto (and ratio? (pair? grip)))
        '()
        (cons (drawing-page v)
              (for*/list ([p (in-list (things-places v))] #:unless (or (ormap (lambda (c) (or (part-of? c p) (part-of? p c))) places) (thing-ends v p)) [b (in-value (thing-box v p))] #:when b) b))))
  (define-values (sx sy guides)
    (snapped (if end (list (car end) (cdr end) (car end) (cdr end)) (around (map box-of tos))) (if (pair? grip) grip '()) (if (> (length others) most-near) (take others most-near) others) (/ near k)))
  (values (if (and (zero? sx) (zero? sy)) tos (by (+ dx (* k sx)) (+ dy (* k sy)))) guides onto))

;; ---- the pointer ------------------------------------------------------------------------------------

(define drag-starts 4)        ; pixels: less is a click
(define (more? e) (and (memq 'shift (event-mods e)) #t))
(define (thing-event el e at pans?)
  (define v (things el))
  (define-values (x y) (if (pointer-event? e) (values (event-x e) (event-y e)) (values 0 0)))
  (define chosen (things-chosen el))
  (cond
    [(not v) #f]
    [(key-event? e) (and (eq? (event-type e) 'key-down) (on-key el (key-event-key e) (event-mods e) at))]
    [(not (pointer-event? e)) #f]
    [else
     (case (event-type e)
       [(pointer-down)
        (define grip (and (eq? (pointer-event-button e) 'left) (grip-at el x y at)))
        (define hit (if grip (one el) (under el x y at #:within (and (not (more? e)) (one el)))))
        (define at-chosen? (and hit (ormap (lambda (c) (part-of? hit c)) chosen)))
        (define (hold! places)
          (things-told! el)
          (define shapes (shapes-now el places))
          (put! el 'hold (held x y places (or grip '()) shapes #f (more? e)))
          #t)
        (cond
          ;; a right click opens the document's menu, which is then about what is there
          [(eq? (pointer-event-button e) 'right) (unless (or at-chosen? (and (not hit) (null? chosen))) (choose! el (if hit (list hit) '()))) #f]
          [(not (eq? (pointer-event-button e) 'left)) #f]
          [(and (not hit) (or (more? e) (not pans?))) (put! el 'hold (band x y x y (if (more? e) chosen '()))) #t]
          [(not hit) (when (pair? chosen) (choose! el '())) #f]
          [(and (= (pointer-event-clicks e) 2) (not grip) (not (more? e)))
           (unless (equal? (list hit) chosen) (choose! el (list hit)))
           (put! el 'hold #f)
           (when (words-here? v hit) (run-callback! el 'on-words))
           #t]
          [else (hold! (if at-chosen? chosen (if (more? e) (append chosen (list hit)) (list hit))))])]
       [(pointer-move)
        (match (its el 'hold)
          [(held from-x from-y places grip shapes moving? again?)
           (define-values (dx dy) (values (- x from-x) (- y from-y)))
           (when (and shapes (has-state? el 'pressed) (or moving? (> (max (abs dx) (abs dy)) drag-starts)))
             (unless moving?
               (put! el 'hold (held from-x from-y places grip shapes #t again?))
               (unless (equal? places chosen) (choose! el places)))
             (define-values (tos guides onto) (dragged-to el places shapes grip dx dy at (more? e) (memq 'alt (event-mods e))))
             (put! el 'moved (list places (froms-of el places shapes) tos))
             (put! el 'guides guides)
             (put! el 'onto onto)
             (invalidate! el '(paint)))
           #t]
          [(band from-x from-y _ _ before) #:when (has-state? el 'pressed) (put! el 'hold (band from-x from-y x y before)) (invalidate! el '(paint)) #t]
          [_ #f])]
       [(pointer-up)
        (define hold (its el 'hold))
        (put! el 'hold #f)
        (put! el 'guides '())
        (put! el 'onto #f)
        (invalidate! el '(paint))
        (match hold
          [(held _ _ places grip _ moving? again?)
           (cond [moving? (things-told! el)]
                 [(not (null? grip)) (void)]
                 [again?
                  (define hit (under el x y at))
                  (define there (and hit (filter (lambda (c) (part-of? hit c)) chosen)))
                  (when hit (choose! el (if (pair? there) (remove* there chosen) (append (filter (lambda (c) (not (part-of? c hit))) chosen) (list hit)))))]
                 [else (let ([hit (under el x y at #:within (one el))]) (unless (equal? (if hit (list hit) '()) chosen) (choose! el (if hit (list hit) '()))))])]
          [(band from-x from-y to-x to-y before)
           (match-define (list left top k) at)
           (define box (list (/ (- (min from-x to-x) left) k) (/ (- (min from-y to-y) top) k) (/ (- (max from-x to-x) left) k) (/ (- (max from-y to-y) top) k)))
           (define (in? b) (and b (<= (first box) (first b)) (<= (second box) (second b)) (>= (third box) (third b)) (>= (fourth box) (fourth b))))
           (define new (append before (filter (lambda (p) (and (not (ormap (lambda (c) (part-of? c p)) before)) (in? (thing-box v p)))) (things-places v))))
           (unless (equal? new chosen) (choose! el new))]
          [_ (void)])
        #f]
       [else #f])]))
(define (part-of? place of) (and (>= (length place) (length of)) (equal? (take place (length of)) of)))
(define (words-here? v place) (or (thing-words v place) (thing-holds-words? v place)))
(define (froms-of el places shapes) (match (its el 'moved) [(list (== places) froms _) froms] [_ shapes]))

(define (things-told! el)
  (define later (its el 'later))
  (when later (put! el 'later #f) (later))
  (match (its el 'moved)
    [(list places froms tos)
     #:when (not (equal? froms tos))
     ;; what comes next begins where this one ends, also before the file was read again
     (put! el 'moved (list places tos tos))
     (run-callback! el 'on-put places froms tos)]
    [_ (void)]))

;; ---- the keys ---------------------------------------------------------------------------------------

;; The arrows move what is chosen, with Shift its right and lower side or a line's second end; Option or Alt for a pixel at a time. It is told once they rest.
(define-values (key-step fine-step rest-ms) (values 6 1 500))
(define (nudge! el dx dy mods at)
  (define places (things-chosen el))
  (define shapes (shapes-now el places))
  (define-values (size? step) (values (memq 'shift mods) (if (memq 'alt mods) fine-step key-step)))
  (when (and shapes (or (one el) (not size?)))
    (define grip (cond [(not size?) '()] [(ends? (car shapes)) 1] [(zero? dy) '(right)] [else '(bottom)]))
    (put! el 'moved (list places (froms-of el places shapes) (for/list ([p (in-list places)] [s (in-list shapes)]) (dragged el p s grip (* step dx) (* step dy) at #f))))
    (invalidate! el '(paint))
    (define later (its el 'later))
    (when later (later))
    (put! el 'later (call-after rest-ms (lambda () (things-told! el)))))
  #t)
(define (choose-next! el back?)
  (define all (things-places (things el)))
  (define chosen (and (pair? (things-chosen el)) (last (things-chosen el))))
  (define at (and chosen (index-where all (lambda (p) (part-of? chosen p)))))
  (choose! el (cond [(null? all) '()] [(not at) (list (if back? (last all) (first all)))] [else (list (list-ref all (modulo ((if back? sub1 add1) at) (length all))))]))
  #t)
(define (on-key el key mods at)
  (define plain? (null? mods))
  (cond
    [(null? (things-chosen el)) (and plain? (eq? key 'enter) (pair? (things-places (things el))) (choose-next! el #f))]
    [(and (memq key '(left right up down)) (andmap (lambda (m) (memq m '(shift alt))) mods))
     (case key [(left) (nudge! el -1 0 mods at)] [(right) (nudge! el 1 0 mods at)] [(up) (nudge! el 0 -1 mods at)] [else (nudge! el 0 1 mods at)])]
    [(and (eq? key 'tab) (or plain? (equal? mods '(shift)))) (choose-next! el (not plain?))]
    [(not plain?) #f]
    [else (case key
            [(escape) (choose! el '()) #t]
            [(enter) (things-told! el) (when (and (one el) (words-here? (things el) (one el))) (run-callback! el 'on-words)) #t]
            [(backspace delete) (things-told! el) (run-callback! el 'on-delete) #t]
            [else #f])]))

(define (thing-cursor el x y at)
  (define grip (and (things el) (match (its el 'hold) [(held _ _ _ grip _ moving? _) (and moving? grip)] [_ (grip-at el x y at)])))
  (cond [(not grip) (and (things el) (under el x y at) 'default)]
        [(null? grip) 'grabbing]
        [(or (number? grip) (pair? (cdr grip))) 'crosshair]
        [(memq (car grip) '(left right)) 'col-resize]
        [else 'row-resize]))
