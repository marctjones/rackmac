#lang racket/base
;; PowerPoint files as slides to look at, and the elements that show one, large and small (docs/SLIDES.md): what the library rackmac/slides (slides.rkt)
;; and a slide show (slide-show.rkt) are made of. Nothing here reads or writes a file.
;;
;; A slide is always laid out in its own points and drawn as a picture as large as it shows, so lines end at the same words at every size.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/main.rkt" call-soon set-property! while-attached!)
         (only-in "../rally/draw.rkt" [rect-h bounds-h] [rect-w bounds-w] draw-image-scaled! fill-rect! gfx-backing-scale render-picture size stroke-rect!)
         (only-in "../rally/element.rkt" define-element element-bounds element-data event-mods event-time event-type event-x event-y invalidate! key-event-key key-event? pointer-event-button
                  pointer-event? properties property run-callback! takes/c wheel-event-dx wheel-event-dy wheel-event? wheel-step)
         (only-in "../rackmac-flow/main.rkt" flow-loss-node flow-loss-what flow-loss-detail flow-text)
         "../rackmac-slides/main.rkt" "../rackmac-pptx/main.rkt"
         "../rackmac-kernel/presentation.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "elsewhere.rkt" "slide-paint.rkt" "slide-pictures.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 (rename-out [presentation? slide-file?] [presentation-count slide-file-count]) shown-slides?
 slide-view slide-view-show! slide-view-find! slide-view-prepare! slide-view-index slide-view-fit slide-view-shape-at slide-thumb end-words
 (contract-out
  [bytes->slide-file (-> bytes? (or/c string? presentation?))]        ; quick; or why it cannot be opened
  [slide-file->bytes (-> presentation? bytes?)]
  [empty-slide-file (-> presentation?)]
  ;; It takes its time, on another processor: for a derived or start-work. A string says why they cannot be shown.
  [read-shown-slides (-> presentation? (or/c string? shown-slides?))]
  [shown-slides-count (-> shown-slides? index/c)]
  ;; Of a slide, by its place from 0.
  [shown-slide-title (-> shown-slides? index/c string?)]                ; "" for one without
  [shown-slide-text (-> shown-slides? index/c string?)]                 ; all of it, but for the notes
  [shown-slide-notes (-> shown-slides? index/c string?)]
  [shown-slide-hidden? (-> shown-slides? index/c boolean?)]             ; one that a talk leaves out
  [shown-slide-missing (-> shown-slides? index/c (listof string?))]     ; sentences for what it does not show
  [shown-slide-ratio (-> shown-slides? (and/c real? positive?))]        ; width by height
  ;; For a change: its name in the file, which stays its own wherever it is moved; and the letters of its notes and of a shape, #f for no such shape.
  [shown-slide-name (-> shown-slides? index/c string?)]
  [shown-slide-notes-words (-> shown-slides? index/c string?)]
  [shown-slide-words (-> shown-slides? index/c list? (or/c #f string?))]
  [shown-slide-shape (-> shown-slides? index/c list? (or/c #f frame?))]
  [shown-slides-changed! (-> shown-slides? shown-slides? void?)]        ; from one reading to the next: takes over the small pictures of slides that are the same
  ;; A value whose text is the slide's, for Copy, and the slide's name from it, or from a name; #f for another value.
  [slide-selection (-> shown-slides? index/c any/c)]
  [slide-selection-name (-> any/c (or/c #f string?))]
  ;; The first slide from this one on, itself too, whose text or notes have these words, and round from the end to the start; or #f.
  [shown-slides-search (->* (shown-slides? string? #:from index/c) (#:case? boolean? #:back? boolean?) (or/c #f index/c))]))
;; (slide-view shown #:index i #:find string #:case? boolean #:name string #:on-go (lambda (to) any)) -> the element that shows a slide as large as fits. to:
;; 'next, 'previous, 'first or 'last, as the keys and the wheel ask for. (slide-view-show! element i) shows another; (slide-view-find! element string case?)
;; marks the words. (slide-view-show! element i shown) shows one of another reading of the file. #:on-shape: is given the place of a shape whose words can be
;; changed when it is clicked, and #f for a click elsewhere. #:ground, for a slide show: 'black, where the slide fills what there is and a click goes to the next one, or 'end, where it is over.
;; (slide-view-prepare! element i) has the pictures of the slide that comes after it ready.
;; (slide-thumb shown #:index i) -> a small one.

;; ---- reading ----------------------------------------------------------------------------------------

(define (bytes->slide-file bytes)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a presentation was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not a PowerPoint file.")])
    (open-presentation bytes)))
(define slide-file->bytes presentation-bytes)
(define (empty-slide-file) (open-presentation (empty-presentation-bytes)))

;; texts, notes: of each slide. missing: a slide's id -> sentences. small: the small pictures of slides, and lines: who waits for one; only the window's
;; thread uses these two.
;; views: how many large ones are in a window.
(struct shown-slides (width height slides texts notes missing pictures small [waiting #:mutable] [views #:mutable]))
(define read-shown-slides
  (kernels-own
   (lambda (p)
     (elsewhere 'read-presentation
                (lambda ()
                  (define v (read-presentation p))
                  (define d (slides-view-deck v))
                  (define slides (list->vector (deck-slides d)))
                  (define missing
                    (for/fold ([all (hasheqv)]) ([l (in-list (reverse (slides-view-losses v)))]) (hash-update all (flow-loss-node l) (lambda (ls) (cons (flow-loss-detail l) ls)) '())))
                  (shown-slides (deck-width d) (deck-height d) slides
                                (for/vector ([s (in-vector slides)])
                                  (string-join (for*/list ([f (in-list (slide-frames s))] #:when (text-frame? f) [t (in-value (flow-text (frame-content f)))] #:unless (string=? t "")) t) "\n"))
                                (for/vector ([s (in-vector slides)]) (flow-text (slide-notes s)))
                                missing (make-slide-pictures (hash-ref (deck-meta d) 'pictures (hash))) (make-hasheqv) '() 0))))))

(define (shown-slides-count v) (vector-length (shown-slides-slides v)))
(define (nth v i) (vector-ref (shown-slides-slides v) i))
(define (shown-slide-title v i) (string-join (string-split (slide-title (nth v i))) " "))
(define (shown-slide-text v i) (vector-ref (shown-slides-texts v) i))
(define (shown-slide-notes v i) (vector-ref (shown-slides-notes v) i))
(define (shown-slide-hidden? v i) (and (hash-ref (slide-attrs (nth v i)) 'hidden? #f) #t))
(define (shown-slide-missing v i) (hash-ref (shown-slides-missing v) (slide-id (nth v i)) '()))
(define (shown-slide-name v i) (hash-ref (slide-attrs (nth v i)) 'part ""))       ; "" for one that is damaged
(define (shown-slide-notes-words v i) (hash-ref (slide-attrs (nth v i)) 'notes-words ""))
(define (shown-slide-shape v i place) (findf (lambda (f) (equal? (hash-ref (frame-attrs f) 'place #f) place)) (slide-frames (nth v i))))
(define (shown-slide-words v i place) (let ([f (shown-slide-shape v i place)]) (and f (hash-ref (frame-attrs f) 'words))))
(define (shown-slides-changed! old new)
  (define-values (n places) (values (shown-slides-count new) (for/hash ([s (in-vector (shown-slides-slides old))] [i (in-naturals)]) (values (hash-ref (slide-attrs s) 'part i) i))))
  (define small (shown-slides-small old))
  (for ([i (in-range n)])
    (define s (nth new i))
    (define before (hash-ref places (hash-ref (slide-attrs s) 'part #f) #f))
    (when (and before (looks-the-same? (nth old before) s))
      (for ([(key kept) (in-hash small)] #:when (and (= (car key) before) (cdr kept))) (hash-set! (shown-slides-small new) (cons i (cdr key)) kept)))))
;; But for its number, which changes when one before it comes or goes, and shows only where the slide says it.
(define (looks-the-same? a b)
  (define (rest-of s) (hash-remove (slide-attrs s) 'number))
  (and (equal? (slide-frames a) (slide-frames b)) (equal? (rest-of a) (rest-of b))))
(define (shown-slide-ratio v) (/ (shown-slides-width v) (shown-slides-height v)))

(struct chosen-slide (shown index)
  #:methods gen:presentable
  [(define (present-title x) (format "Slide ~a" (add1 (chosen-slide-index x))))
   (define (present-text x) (shown-slide-text (chosen-slide-shown x) (chosen-slide-index x)))])
(define (slide-selection v i) (chosen-slide v i))
(define (slide-selection-name v)
  (cond [(chosen-slide? v) (shown-slide-name (chosen-slide-shown v) (chosen-slide-index v))] [(string? v) v] [else #f]))

(define (finder words case?) (regexp (string-append (if case? "" "(?i:") (regexp-quote words) (if case? "" ")"))))
(define (shown-slides-search v words #:from from #:case? [case? #f] #:back? [back? #f])
  (define n (shown-slides-count v))
  (define rx (finder words case?))
  (and (not (string=? words ""))
       (for/first ([k (in-range n)]
                   #:do [(define i (modulo (if back? (- from k) (+ from k)) n))]
                   #:when (or (regexp-match? rx (shown-slide-text v i)) (regexp-match? rx (shown-slide-notes v i))))
         i)))

;; ---- a slide as a picture ---------------------------------------------------------------------------

;; A slide so many device pixels wide, and whether it has all its pictures. picture-of: as slide-picture! gives them, for a width in those pixels.
(define (slide->picture v i wide picture-of find [hints? #f])
  (define scale (/ wide (shown-slides-width v)))
  (define whole? #t)
  (define picture
    (render-picture (inexact->exact (ceiling (shown-slides-width v))) (inexact->exact (ceiling (shown-slides-height v)))
                    (lambda (g)
                      (paint-slide! g (nth v i) (shown-slides-width v) (shown-slides-height v) #:find find #:hints? hints?
                                    #:picture-of (lambda (name points)
                                                   (define-values (p all?) (picture-of name (* scale points)))
                                                   (unless all? (set! whole? #f))
                                                   p)))
                    #:scale scale))
  (values picture whole?))

(define edge "#40808080")
(define (its el key default) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))

;; ---- the large one ----------------------------------------------------------------------------------

(define usual-margin 12)
(define end-words "End of the slide show. Press Escape to leave it.")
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
  (if (positive? fit) (values (/ (- w (* fit (shown-slides-width v))) 2) (/ (- h (* fit (shown-slides-height v))) 2) fit) (values #f #f #f)))
;; The place of the shape there whose words can be changed, the one drawn last, or #f.
(define (slide-view-shape-at el x y)
  (define b (element-bounds el))
  (define-values (left top fit) (slide-view-fit el (bounds-w b) (bounds-h b)))
  (define-values (px py) (if fit (values (/ (- x left) fit) (/ (- y top) fit)) (values -1 -1)))
  (for/last ([f (in-list (slide-frames (nth (property el 'shown) (property el 'index))))]
             #:when (hash-ref (frame-attrs f) 'place #f)
             #:when (let ([r (frame-box f)]) (and (<= (rect-x r) px (+ (rect-x r) (rect-w r))) (<= (rect-y r) py (+ (rect-y r) (rect-h r))))))
    (hash-ref (frame-attrs f) 'place)))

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
    (define key (list v i its-w scale words (property el 'case?)))
    (define kept (its el 'kept #f))       ; (vector key picture whole?)
    (define now
      (cond
        [(and kept (equal? (vector-ref kept 0) key) (vector-ref kept 2)) kept]
        [else
         (slide-pictures-wanted! pictures el (slide-picture-names (nth v i)))
         (define rx (and (not (string=? words "")) (finder words (property el 'case?))))
         (define-values (picture whole?)
           (slide->picture v i (max 1 (* scale its-w)) (lambda (name wide) (slide-picture! pictures name wide)) (and rx (lambda (text) (regexp-match-positions* rx text))) (and (property el 'on-shape) #t)))
         (vector key picture whole?)]))
    (put! el 'kept now)
    (draw-image-scaled! g (vector-ref now 1) x y its-w its-h)
    (unless (property el 'ground) (stroke-rect! g edge 1 x y its-w its-h))))

;; A wheel or two fingers go one slide on after so many pixels, and then no other for a moment, since fingers go on for long.
(define-values (wheel-far wheel-rest) (values 60 350))
(define (on-event el e)
  (define (go to) (run-callback! el 'on-go to) #t)
  (cond
    [(key-event? e)
     (and (eq? (event-type e) 'key-down) (null? (event-mods e))
          (case (key-event-key e)
            [(right down page-down #\space) (go 'next)] [(left up page-up backspace) (go 'previous)]
            [(home) (go 'first)] [(end) (go 'last)] [else #f]))]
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
    ;; so that a click gives it the keyboard, and a right click opens the document's menu
    [(pointer-event? e)
     (and (eq? (event-type e) 'pointer-down) (eq? (pointer-event-button e) 'left)
          (cond [(property el 'ground) (go 'next)]
                [else (when (property el 'on-shape) (run-callback! el 'on-shape (slide-view-shape-at el (event-x e) (event-y e)))) #t]))]
    [else #f]))

(define-element slide-canvas
  #:properties (properties [shown #f paint accessibility #:contract (or/c #f shown-slides?)]
                           [index 0 paint accessibility #:contract index/c]
                           [find "" paint #:contract string?]
                           [case? #f paint #:contract boolean?]
                           [ground #f paint #:contract (or/c #f 'black 'end)]
                           [on-shape #f #:contract (or/c #f (takes/c (-> (or/c #f list?) any)))]
                           [on-go #f #:contract (or/c #f (takes/c (-> symbol? any)))])
  #:content 'shown
  #:intrinsic (lambda (_el) (size 60 60))      ; it takes the room it is given
  #:paint paint-large
  #:hit (lambda (_el _x _y) #t)
  #:on-event on-event
  #:focusable? #t
  #:role 'image)

(define (slide-view v #:index [index 0] #:find [find ""] #:case? [case? #f] #:name [name "Slide"] #:grow [grow 1] #:ground [ground #f] #:on-shape [on-shape #f] #:on-go on-go)
  (define el (slide-canvas v #:index index #:find find #:case? case? #:name name #:grow grow #:ground ground #:on-shape on-shape #:on-go on-go))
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
  (unless (eq? v (property el 'shown))
    (define stop (its el 'stop #f))
    (set-property! el 'index 0)          ; which every reading with a slide has
    (set-property! el 'shown v)
    (when stop (put! el 'stop (listen! el)) (stop)))
  (set-property! el 'index i))
(define (slide-view-index el) (property el 'index))
(define (slide-view-prepare! el i)
  (define v (property el 'shown))
  (define pictures (shown-slides-pictures v))
  (define names (slide-picture-names (nth v i)))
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
  #:properties (properties [shown #f paint accessibility #:contract (or/c #f shown-slides?)] [index 0 paint accessibility #:contract index/c])
  #:content 'shown
  #:intrinsic (lambda (_el) (size 96 54))
  #:paint paint-small
  #:role 'image)
