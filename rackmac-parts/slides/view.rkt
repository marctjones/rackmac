#lang rackmac/part
;; A slide as large as fits, and a small one (docs/SLIDES.md). A canvas that hears the pointer takes the right click, so these are elements of the part's own.
;; Boxes are lists of the slide's points: left, top, width and height.
(require racket/list rackmac/elements rackmac/slides "shown.rkt")
(provide slide-view slide-view-show! slide-view-find! slide-view-prepare! slide-view-index slide-view-fit slide-view-choose! slide-view-chosen slide-thumb)

(define (its el key default) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (room el) (let ([b (element-bounds el)]) (values (rect-w b) (rect-h b))))

;; ---- the large one ----------------------------------------------------------------------------------

(define edge "#40808080")
(define usual-margin 12)
(define (paint-large el g w h)
  (define ground (property el 'ground))
  (when ground (fill-rect! g "#000000" 0 0 w h))
  (if (eq? ground 'end) (paint-words! g end-words "#c0c0c0" w h) (paint-fitted el g w h (if ground 0 usual-margin))))
;; How many pixels a point of the slide is.
(define (fit-of v w h margin) (min (/ (- w (* 2 margin)) (shown-slides-width v)) (/ (- h (* 2 margin)) (shown-slides-height v))))
;; Where the slide is in an element so large: its left, its top, and the pixels a point; or three #f when there is no room for it.
(define (slide-view-fit el w h)
  (define v (property el 'shown))
  (define fit (if v (fit-of v w h usual-margin) 0))
  (if (and v (positive? fit)) (values (/ (- w (* fit (shown-slides-width v))) 2) (/ (- h (* fit (shown-slides-height v))) 2) fit) (values #f #f #f)))
;; A point of the element as one of the slide, and how many of the slide's points a pixel is; or three #f.
(define (point-at el x y)
  (define-values (w h) (room el))
  (define-values (left top fit) (slide-view-fit el w h))
  (if fit (values (/ (- x left) fit) (/ (- y top) fit) (/ 1 fit)) (values #f #f #f)))
(define reach 5)              ; pixels, that a thin line is easier to hit by, and a place to take hold of
(define (slide-view-shape-at el x y)
  (define-values (px py by) (point-at el x y))
  (and px (shown-slide-place-at (property el 'shown) (property el 'index) px py by)))

;; The link that a click there follows, as (cons where words), or #f. On a slide that can be changed a click chooses, and one with Command or Control follows.
(define (link-to-follow el x y mods)
  (define-values (px py _by) (if (and (property el 'shown) (property el 'on-link) (not (eq? (property el 'ground) 'end)) (or (not (property el 'on-box)) (memq (shortcut-mod) mods))) (point-at el x y) (values #f #f #f)))
  (and px (shown-slide-link-at (property el 'shown) (property el 'index) px py)))

;; ---- what is chosen ---------------------------------------------------------------------------------

;; In the element's data. chosen: a place, or #f. moved: (cons movable box), the box that a drag or the arrows gave it, until the file was read again. held: while
;; the mouse is down, (vector x y movable sides box moving?): where that was, and what it has hold of.
(define (slide-view-chosen el) (its el 'chosen #f))
(define (slide-view-choose! el place)
  (put! el 'chosen place)
  (put! el 'moved #f)
  (put! el 'told-box #f)
  (invalidate! el '(paint)))
(define (its-movable el place) (let ([v (property el 'shown)]) (and v (< (property el 'index) (shown-slides-count v)) (shown-slide-movable v (property el 'index) place))))
;; As the file has it once it was told of a drag, which may not have been read again yet.
(define (movable-now el place)
  (define m (its-movable el place))
  (define moved (its el 'moved #f))
  (if (and m moved (equal? (movable-place (car moved)) (movable-place m))) (car moved) m))
(define (box-now el m) (let ([moved (its el 'moved #f)]) (if (and moved (equal? (movable-place (car moved)) (movable-place m))) (cdr moved) (movable-box-list m))))
(define (chosen-box el)      ; and whether it can be made another size
  (define place (slide-view-chosen el))
  (define m (movable-now el place))
  (define f (and place (not m) (shown-slide-shape-box (property el 'shown) (property el 'index) place)))
  (values (cond [m (box-now el m)] [f f] [else #f]) (and m (movable-resize? m))))
(define-values (line-ink grip-size) (values "#1a73e8" 8))
(define (paint-chosen el g left top fit)
  (define-values (b resize?) (chosen-box el))
  (when b
    (define-values (x y w h) (values (+ left (* fit (first b))) (+ top (* fit (second b))) (* fit (third b)) (* fit (fourth b))))
    (stroke-rect! g "#ffffff" 3 x y w h)
    (stroke-rect! g line-ink 1.5 x y w h)
    (when resize?
      (for ([at (in-list (frame-grips (list x y w h) (* 4 reach)))])
        (define-values (gx gy) (values (- (second at) (/ grip-size 2)) (- (third at) (/ grip-size 2))))
        (fill-rect! g "#ffffff" gx gy grip-size grip-size)
        (stroke-rect! g line-ink 1.5 gx gy grip-size grip-size)))))

;; Pressed: it takes hold of a side or a corner of what is chosen, or of what is there.
(define (take-hold! el x y)
  (define-values (px py by) (point-at el x y))
  (define chosen (and px (property el 'on-box) (movable-now el (slide-view-chosen el))))
  (define sides (and chosen (movable-resize? chosen) (grip-under (box-now el chosen) px py (* reach by))))
  (define m (if sides chosen (and px (property el 'on-box) (movable-now el (slide-view-shape-at el x y)))))
  (put! el 'held (vector x y m (or sides '()) (and m (box-now el m)) #f)))
(define drag-starts 4)        ; pixels: less is a click
(define (drag! el x y mods)
  (define h (its el 'held #f))
  (when (and h (vector-ref h 2))
    (define-values (dx dy) (values (- x (vector-ref h 0)) (- y (vector-ref h 1))))
    (define-values (_px _py by) (point-at el x y))
    (when (or (vector-ref h 5) (> (max (abs dx) (abs dy)) drag-starts))
      (define m (vector-ref h 2))
      (unless (vector-ref h 5)
        (put! el 'held (vector (vector-ref h 0) (vector-ref h 1) m (vector-ref h 3) (vector-ref h 4) #t))
        (unless (equal? (let ([c (slide-view-chosen el)]) (and c (take c 1))) (movable-place m)) (slide-view-choose! el (movable-place m)) (run-callback! el 'on-choose (movable-place m))))
      (put! el 'moved (cons m (box-dragged (vector-ref h 4) (vector-ref h 3) (* by dx) (* by dy) #:ratio? (or (movable-ratio? m) (memq 'shift mods)))))
      (invalidate! el '(paint)))))
(define (let-go! el x y)
  (define h (its el 'held #f))
  (put! el 'held #f)
  (cond [(not h) #f]
        [(vector-ref h 5) (box-told! el)]
        [(pair? (vector-ref h 3)) (void)]
        [else (run-callback! el 'on-shape (slide-view-shape-at el x y))]))
(define (box-told! el)
  (define later (its el 'later #f))
  (when (procedure? later) (later))
  (put! el 'later #f)
  (define moved (its el 'moved #f))
  (when (and moved (not (equal? (cdr moved) (movable-box-list (car moved)))) (not (equal? (cdr moved) (its el 'told-box #f))))
    ;; what comes next begins where this one ends, also before the file was read again
    (put! el 'told-box (cdr moved))
    (run-callback! el 'on-box (car moved) (cdr moved))))

;; The arrows move what is chosen, with Shift its right and lower side; Option or Alt for a point at a time. It is told once they rest.
(define-values (key-step fine-step rest-ms) (values 6 1 500))
(define (nudge! el dx dy mods)
  (define m (movable-now el (slide-view-chosen el)))
  (define-values (size? step) (values (memq 'shift mods) (if (memq 'alt mods) fine-step key-step)))
  (when (and m (property el 'on-box) (or (not size?) (movable-resize? m)))
    (put! el 'moved (cons m (box-dragged (box-now el m) (cond [(not size?) '()] [(zero? dy) '(right)] [else '(bottom)]) (* step dx) (* step dy))))
    (invalidate! el '(paint))
    (define later (its el 'later #f))
    (when (procedure? later) (later))
    (put! el 'later (call-after rest-ms (lambda () (box-told! el)))))
  #t)
(define (choose-next! el back?)
  (define all (map movable-place (shown-slide-movables (property el 'shown) (property el 'index))))
  (define at (index-of all (let ([c (slide-view-chosen el)]) (and c (take c 1)))))
  (define to (cond [(null? all) #f] [(not at) (if back? (last all) (first all))] [else (list-ref all (modulo ((if back? sub1 add1) at) (length all)))]))
  (tell-chosen! el to)
  #t)
(define (tell-chosen! el place)
  (box-told! el)
  (slide-view-choose! el place)
  (run-callback! el 'on-choose place))
(define (on-chosen-key el key mods)
  (define plain? (null? mods))
  (cond
    [(and (memq key '(left right up down)) (for/and ([m (in-list mods)]) (memq m '(shift alt))))
     (case key [(left) (nudge! el -1 0 mods)] [(right) (nudge! el 1 0 mods)] [(up) (nudge! el 0 -1 mods)] [else (nudge! el 0 1 mods)])]
    [(and (eq? key 'tab) (or plain? (equal? mods '(shift)))) (choose-next! el (not plain?))]
    [(not plain?) #f]
    [else (case key
            [(escape) (tell-chosen! el #f) #t]
            [(enter) (box-told! el) (run-callback! el 'on-shape (slide-view-chosen el)) #t]
            ;; without this they would go to the slide before
            [(backspace delete) (box-told! el) (run-callback! el 'on-delete) #t]
            [else #f])]))
(define (cursor el x y)
  (define-values (px py by) (if (and (property el 'shown) (property el 'on-box) (not (property el 'ground))) (point-at el x y) (values #f #f #f)))
  (define m (and px (its-movable el (slide-view-chosen el))))
  (define sides (cond [(its el 'held #f) => (lambda (h) (and (vector-ref h 5) (vector-ref h 3)))]
                      [else (and m (movable-resize? m) (grip-under (box-now el m) px py (* reach by)))]))
  (cond [(not sides) (and (link-to-follow el x y '()) 'pointer)] [(null? sides) 'grabbing] [(pair? (cdr sides)) 'crosshair] [(memq (car sides) '(left right)) 'col-resize] [else 'row-resize]))

(define (paint-fitted el g w h margin)
  (define v (property el 'shown))
  (define i (property el 'index))
  (when (and v (< i (shown-slides-count v)) (> w (* 2 margin)) (> h (* 2 margin)))
    (define fit (fit-of v w h margin))
    (define scale (gfx-backing-scale g))
    (define (whole n) (/ (round (* n scale)) scale))
    (define-values (its-w its-h) (values (whole (* fit (shown-slides-width v))) (whole (* fit (shown-slides-height v)))))
    (define-values (x y) (values (whole (/ (- w its-w) 2)) (whole (/ (- h its-h) 2))))
    (define pictures (shown-slides-pictures v))
    (define words (property el 'find))
    (define step (property el 'step))
    (define key (list v i its-w scale words (property el 'case?) step))
    (define kept (its el 'kept #f))       ; (vector key picture whole?)
    (define now
      (cond
        [(and kept (equal? (vector-ref kept 0) key) (vector-ref kept 2)) kept]
        [else
         (slide-pictures-wanted! pictures el (shown-slide-picture-names v i))
         (define rx (and (not (string=? words "")) (shown-slide-find words (property el 'case?))))
         (define-values (picture whole?)
           (slide->picture v i (max 1 (* scale its-w)) (lambda (name wide) (slide-picture! pictures name wide)) (and rx (lambda (text) (regexp-match-positions* rx text))) (and (property el 'on-shape) #t) #:step step))
         (vector key picture whole?)]))
    (put! el 'kept now)
    (draw-image-scaled! g (vector-ref now 1) x y its-w its-h)
    (unless (property el 'ground)
      (stroke-rect! g edge 1 x y its-w its-h)
      (paint-chosen el g x y fit))))

;; A wheel or two fingers go one slide on after so many pixels, and then no other for a moment, since fingers go on for long.
(define-values (wheel-far wheel-rest) (values 60 350))
(define (did f) (and f (begin (f) #t)))
(define (on-event el e)
  (define (go to) (run-callback! el 'on-go to) #t)
  (cond
    [(key-event? e)
     (and (eq? (event-type e) 'key-down)
          (or (and (slide-view-chosen el) (not (property el 'ground)) (on-chosen-key el (key-event-key e) (event-mods e)))
              ;; as the menu does them, where that does not get the keys first. Paste stays the window's.
              (and (shortcut? e) (not (property el 'ground))
                   (case (key-event-key e) [(#\c) (did (property el 'on-copy))] [(#\x) (did (property el 'on-cut))] [else #f]))
              (and (null? (event-mods e)) (eq? (key-event-key e) 'enter) (property el 'on-choose) (not (property el 'ground)) (choose-next! el #f))
              (and (null? (event-mods e))
                   (case (key-event-key e)
                     [(right down page-down #\space) (go 'next)] [(left up page-up backspace) (go 'previous)]
                     [(home) (go 'first)] [(end) (go 'last)] [else #f]))))]
    [(wheel-event? e)
     (define-values (dx dy) (values (wheel-event-dx e) (wheel-event-dy e)))
     (define by (* wheel-step (if (> (abs dx) (abs dy)) dx dy)))
     (define now (event-time e))
     (cond
       [(or (zero? by) (< (- now (its el 'went -inf.0)) wheel-rest)) (put! el 'far 0)]
       [else
        (define far (+ by (its el 'far 0)))
        (cond [(>= (abs far) wheel-far) (put! el 'far 0) (put! el 'went now) (go (if (positive? far) 'next 'previous))]
              [else (put! el 'far far)])])
     #t]
    [(pointer-event? e)
     (case (event-type e)
       [(pointer-down)
        ;; a right click opens the document's menu, which is then about what is there
        (when (and (eq? (pointer-event-button e) 'right) (property el 'on-choose) (not (property el 'ground)))
          (tell-chosen! el (slide-view-shape-at el (event-x e) (event-y e))))
        (and (eq? (pointer-event-button e) 'left)
             (cond [(link-to-follow el (event-x e) (event-y e) (event-mods e)) => (lambda (its) (run-callback! el 'on-link (car its) (cdr its)) #t)]
                   [(property el 'ground) (go 'next)]
                   [else (when (property el 'on-shape) (take-hold! el (event-x e) (event-y e))) #t]))]
       [(pointer-move) (and (its el 'held #f) (has-state? el 'pressed) (begin (drag! el (event-x e) (event-y e) (event-mods e)) #t))]
       [(pointer-up) (let-go! el (event-x e) (event-y e)) #f]
       [else #f])]
    [else #f]))

(define-element slide-canvas
  #:properties (properties [shown #f paint accessibility]
                           [index 0 paint accessibility]
                           [find "" paint]
                           [case? #f paint]
                           [step #f paint]          ; in a show: how far it is on this slide
                           [ground #f paint]
                           [on-shape #f]
                           [on-choose #f]
                           [on-delete void]
                           [on-box #f]
                           [on-go #f]
                           [on-link #f]
                           [on-copy #f]
                           [on-cut #f])
  #:content 'shown
  #:intrinsic (lambda (_el) (size 60 60))      ; it takes the room it is given
  #:paint paint-large
  #:hit (lambda (_el _x _y) #t)
  #:on-event on-event
  #:cursor cursor
  #:focusable? #t
  #:role 'image)

(define (slide-view v #:index [index 0] #:find [find ""] #:case? [case? #f] #:name [name "Slide"] #:grow [grow 1] #:ground [ground #f] #:step [step #f] #:on-shape [on-shape #f] #:on-choose [on-choose #f] #:on-box [on-box #f] #:on-delete [on-delete void] #:on-go [on-go #f] #:on-link [on-link #f] #:on-copy [on-copy #f] #:on-cut [on-cut #f])
  (define el (slide-canvas v #:index index #:find find #:case? case? #:name name #:grow grow #:ground ground #:step step #:on-shape on-shape #:on-choose on-choose #:on-box on-box #:on-delete on-delete #:on-go on-go #:on-link on-link #:on-copy on-copy #:on-cut on-cut))
  (while-attached! el
    (lambda ()
      (put! el 'stop (listen! el))
      (lambda ()
        ((its el 'stop void))
        (hash-remove! (element-data el) 'stop)
        (hash-remove! (element-data el) 'kept))))
  el)
;; While it is in a window it hears of the pictures of what it shows.
(define (listen! el)
  (define v (property el 'shown))
  (set-shown-slides-views! v (add1 (shown-slides-views v)))
  (define stop
    (slide-pictures-listen! (shown-slides-pictures v) el
                            (lambda ()
                              (invalidate! el '(paint))
                              (again! v))))
  (lambda ()
    (stop)
    (set-shown-slides-views! v (sub1 (shown-slides-views v)))
    (when (zero? (shown-slides-views v))
      (hash-clear! (shown-slides-small v))
      (set-shown-slides-waiting! v '()))))
(define (slide-view-show! el i [v (property el 'shown)])
  (define at (property el 'index))
  (unless (eq? v (property el 'shown))
    (define stop (its el 'stop #f))
    (set-property! el 'index 0)          ; which every reading with a slide has
    (set-property! el 'shown v)
    (when stop (put! el 'stop (listen! el)) (stop)))
  (define moved (its el 'moved #f))
  ;; what the arrows do now goes on
  (when (and moved (equal? (cdr moved) (movable-box-list (car moved)))) (put! el 'moved #f))
  (unless (= i at) (put! el 'chosen #f) (put! el 'moved #f))
  (set-property! el 'index i))
(define (slide-view-index el) (property el 'index))
(define (slide-view-prepare! el i)
  (define v (property el 'shown))
  (define pictures (shown-slides-pictures v))
  (define names (shown-slide-picture-names v i))
  (slide-pictures-wanted! pictures (list el 'next) names)
  (for ([name (in-list names)]) (slide-picture! pictures name +inf.0)))
(define (slide-view-find! el words case?) (set-property! el 'find words) (set-property! el 'case? case?))

;; ---- the small ones ---------------------------------------------------------------------------------

;; small: (cons index device pixels wide) -> (cons picture whole?). They are made one at a time, so that the window does what else there is to do between
;; two of them.
(define most-small 200)
(define (paint-small el g w h)
  (define v (property el 'shown))
  (define i (property el 'index))
  (when (and v (< i (shown-slides-count v)) (positive? w) (positive? h))
    (define its-w (min w (* h (shown-slide-ratio v))))
    (define its-h (/ its-w (shown-slide-ratio v)))
    (define wide (max 1 (inexact->exact (round (* its-w (gfx-backing-scale g))))))
    (define kept (hash-ref (shown-slides-small v) (cons i wide) #f))
    (when kept (draw-image-scaled! g (car kept) 0 0 its-w its-h))
    (unless (and kept (cdr kept)) (wait! v el i wide (and kept #t)))
    (stroke-rect! g edge 1 0 0 its-w its-h)))

;; waiting: (list element index wide) of those to make. One that lacks a picture is made again when one has come.
(define (wait! v el i wide made?)
  (define others (filter (lambda (o) (not (eq? (car o) el))) (shown-slides-waiting v)))
  (set-shown-slides-waiting! v (append others (list (list el i wide))))
  (unless made? (call-soon (lambda () (make-one! v)))))
(define (again! v) (for ([_ (in-list (shown-slides-waiting v))]) (call-soon (lambda () (make-one! v)))))
(define (make-one! v)
  (define waiting (shown-slides-waiting v))
  (when (pair? waiting)
    (define-values (el i wide) (apply values (car waiting)))
    (set-shown-slides-waiting! v (cdr waiting))
    (when (and (eq? (property el 'shown) v) (= (property el 'index) i))
      (define small (shown-slides-small v))
      (define-values (picture whole?) (slide->picture v i wide (lambda (name _wide) (slide-picture! (shown-slides-pictures v) name 'small)) #f))
      (when (>= (hash-count small) most-small) (hash-clear! small))
      (hash-set! small (cons i wide) (cons picture whole?))
      (invalidate! el '(paint)))))

(define-element slide-thumb
  #:properties (properties [shown #f paint accessibility] [index 0 paint accessibility])
  #:content 'shown
  #:intrinsic (lambda (_el) (size 96 54))
  #:paint paint-small
  #:role 'image)
