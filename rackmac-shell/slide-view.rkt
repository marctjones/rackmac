#lang racket/base
;; PowerPoint files as slides to look at, and the elements that show one, large and small (docs/SLIDES.md): what the library rackmac/slides (slides.rkt)
;; and a slide show (slide-show.rkt) are made of. Nothing here reads or writes a file.
;;
;; A slide is always laid out in its own points and drawn as a picture as large as it shows, so lines end at the same words at every size.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-after call-soon set-property! while-attached!)
         (only-in "../rally/rally/draw.rkt" [rect-h bounds-h] [rect-w bounds-w] draw-image-scaled! fill-rect! gfx-backing-scale render-picture size stroke-rect!)
         (only-in "../rally/rally/element.rkt" define-element element-bounds element-data event-mods event-time event-type event-x event-y has-state? invalidate! key-event-key key-event? pointer-event-button
                  pointer-event? properties property run-callback! shortcut? takes/c wheel-event-dx wheel-event-dy wheel-event? wheel-step)
         (only-in "workspace.rkt" do-in-focus!)
         (only-in "../rackmac-flow/main.rkt" cell-attrs cell-children make-flow-doc flow-loss-node flow-loss-what flow-loss-detail flow-text)
         "../rackmac-slides/main.rkt" "../rackmac-pptx/main.rkt"
         "../rackmac-kernel/presentation.rkt" "../rackmac-kernel/presented.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "elsewhere.rkt" "slide-frame.rkt" "slide-paint.rkt" "slide-pictures.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 (rename-out [presentation? slide-file?] [presentation-count slide-file-count]) shown-slides?
 slide-view slide-view-show! slide-view-find! slide-view-prepare! slide-view-index slide-view-fit slide-view-shape-at slide-view-choose! slide-view-chosen slide-thumb end-words
 (contract-out
  [bytes->slide-file (-> bytes? (or/c string? presentation?))]        ; quick; or why it cannot be opened
  [slide-file->bytes (-> presentation? bytes?)]
  [empty-slide-file (-> presentation?)]
  ;; It takes its time, on another processor: for a derived or start-work. A string says why they cannot be shown.
  [read-shown-slides (-> presentation? (or/c string? shown-slides?))]
  [slides-view->shown (-> slides-view? shown-slides?)]                 ; for what another reader made (to-read.rkt)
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
  [shown-slide-shape (-> shown-slides? index/c list? (or/c #f frame?))]          ; a table's cell too, as a frame of its own
  [shown-slide-movables (-> shown-slides? index/c (listof movable?))]    ; what can be moved on it
  [shown-slide-next-cell (-> shown-slides? index/c list? boolean? (or/c #f list?))]      ; the place of the cell after a table's cell, or before it; itself at the end; #f for a place in no table
  ;; What stands on it: its place among the things there and its id in the file, for the place of that, or of something in it.
  [shown-slide-thing (-> shown-slides? index/c (or/c #f list?) (or/c #f (cons/c index/c (or/c #f string?))))]
  ;; After another reading: where the thing at this place is now, or #f when it is gone; and the place of the one that has come, or #f.
  [shown-slide-place-now (-> shown-slides? index/c shown-slides? index/c (or/c #f list?) (or/c #f list?))]
  [shown-slide-come (-> shown-slides? index/c shown-slides? index/c (or/c #f list?))]
  [shown-slide-picture? (-> shown-slides? index/c list? boolean?)]      ; whether it is a picture that can be replaced
  [shown-slides-changed! (-> shown-slides? shown-slides? void?)]        ; from one reading to the next: takes over the small pictures of slides that are the same
  ;; A value whose text is the slide's, for Copy, and the slide's name from it, or from a name; #f for another value. place: of what is chosen on it, or #f;
  ;; words, range: the letters there, and which of them, as while they are typed in.
  [slide-selection (->* (shown-slides? index/c) (#:place (or/c #f list?) #:words (or/c #f string?) #:range (or/c #f (cons/c index/c index/c))) any/c)]
  [slide-selection-place (-> any/c (or/c #f list?))]
  [slide-selection-words (-> any/c (or/c #f string?))]
  [slide-selection-range (-> any/c (or/c #f (cons/c index/c index/c)))]
  [slide-selection-picture? (-> any/c boolean?)]
  [slide-selection-thing (-> any/c (or/c #f (cons/c index/c (or/c #f string?))))]
  [slide-selection-cell? (-> any/c boolean?)]                          ; one of a table
  [slide-selection-shape (-> any/c (or/c #f frame?))]
  [slide-selection-in (-> any/c any/c)]                                 ; the one of these that a command's context-subject has, or #f
  [slide-selection-name (-> any/c (or/c #f string?))]
  ;; The first slide from this one on, itself too, whose text or notes have these words, and round from the end to the start; or #f.
  [shown-slides-search (->* (shown-slides? string? #:from index/c) (#:case? boolean? #:back? boolean?) (or/c #f index/c))]))
;; (slide-view shown #:index i #:find string #:case? boolean #:name string #:on-go (lambda (to) any)) -> the element that shows a slide as large as fits. to:
;; 'next, 'previous, 'first or 'last, as the keys and the wheel ask for. (slide-view-show! element i) shows another; (slide-view-find! element string case?)
;; marks the words. (slide-view-show! element i shown) shows one of another reading of the file. #:on-shape: is given the place of a shape whose words can be
;; changed when it is clicked, and #f for a click elsewhere. Of another thing that is on the slide it is given the place too, so whoever hears it asks what is there.
;; (slide-view-choose! element place): puts a frame round it, with places to take hold of; #f takes the frame away. #:on-choose: is given the place, or #f, when a
;; key chooses. #:on-delete: Delete was pressed for what is chosen. #:on-box: is given what was moved or made larger (a movable) and its new box. #:ground, for a slide show: 'black, where the slide fills what there is and a click goes to the next one, or 'end, where it is over.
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
                (lambda () (slides-view->shown (read-presentation p)))))))
(define (slides-view->shown v)
  (define d (slides-view-deck v))
  (define slides (list->vector (deck-slides d)))
  (define missing
    (for/fold ([all (hasheqv)]) ([l (in-list (reverse (slides-view-losses v)))]) (hash-update all (flow-loss-node l) (lambda (ls) (cons (flow-loss-detail l) ls)) '())))
  (shown-slides (deck-width d) (deck-height d) slides
                (for/vector ([s (in-vector slides)])
                  (string-join (for*/list ([f (in-list (slide-frames s))] #:when (text-frame? f) [t (in-value (flow-text (frame-content f)))] #:unless (string=? t "")) t) "\n"))
                (for/vector ([s (in-vector slides)]) (flow-text (slide-notes s)))
                missing (make-slide-pictures (hash-ref (deck-meta d) 'pictures (hash))) (make-hasheqv) '() 0))

(define (shown-slides-count v) (vector-length (shown-slides-slides v)))
(define (nth v i) (vector-ref (shown-slides-slides v) i))
(define (shown-slide-title v i) (string-join (string-split (slide-title (nth v i))) " "))
(define (shown-slide-text v i) (vector-ref (shown-slides-texts v) i))
(define (shown-slide-notes v i) (vector-ref (shown-slides-notes v) i))
(define (shown-slide-hidden? v i) (and (hash-ref (slide-attrs (nth v i)) 'hidden? #f) #t))
(define (shown-slide-missing v i) (hash-ref (shown-slides-missing v) (slide-id (nth v i)) '()))
(define (shown-slide-name v i) (hash-ref (slide-attrs (nth v i)) 'part ""))       ; "" for one that is damaged
(define (shown-slide-notes-words v i) (hash-ref (slide-attrs (nth v i)) 'notes-words ""))
(define (shown-slide-shape v i place)
  (define frames (slide-frames (nth v i)))
  (or (findf (lambda (f) (equal? (hash-ref (frame-attrs f) 'place #f) place)) frames)
      (for*/first ([f (in-list frames)] #:when (inside? place f)
                   [c (in-list (table-cell-boxes f))] #:when (equal? (hash-ref (cell-attrs (car c)) 'place #f) place))
        (frame (frame-id f) 'shape (cdr c) (make-flow-doc (cell-children (car c))) (cell-attrs (car c))))))
(define (shown-slide-next-cell v i place back?)
  (define places
    (for/first ([f (in-list (slide-frames (nth v i)))] #:when (inside? place f))
      (filter values (map (lambda (c) (hash-ref (cell-attrs (car c)) 'place #f)) (table-cell-boxes f)))))
  (define at (and places (index-of places place)))
  (and at (list-ref places (max 0 (min (sub1 (length places)) ((if back? sub1 add1) at))))))
;; Whether the place is one in this table.
(define (inside? place f)
  (define its (hash-ref (frame-attrs f) 'place #f))
  (and its (eq? (frame-kind f) 'table) (> (length place) (length its)) (equal? (take place (length its)) its)))
(define (shape-says v i place key) (let ([f (and place (shown-slide-shape v i place))]) (and f (hash-ref (frame-attrs f) key #f))))
(define (shown-slide-words v i place) (shape-says v i place 'words))
(define (shown-slide-picture? v i place) (and (shape-says v i place 'picture?) #t))
(define (shown-slide-movables v i) (hash-ref (slide-attrs (nth v i)) 'movables '()))
(define (things v i) (hash-ref (slide-attrs (nth v i)) 'things '()))
(define (shown-slide-thing v i place) (and (pair? place) (assv (car place) (things v i))))
;; An id names one thing, but there are files in which several have the same.
(define (shown-slide-place-now old i new j place)
  (define its (shown-slide-thing old i place))
  (define (with-its-id v i) (filter (lambda (t) (equal? (cdr t) (cdr its))) (things v i)))
  (cond [(not its) #f]
        [(and (= (length (with-its-id old i)) 1) (= (length (with-its-id new j)) 1)) (cons (car (first (with-its-id new j))) (cdr place))]
        [(member its (things new j)) place]
        [else #f]))
(define (shown-slide-come old i new j)
  (define before (map cdr (things old i)))
  (define come (filter (lambda (t) (not (member (cdr t) before))) (things new j)))
  (and (= (length come) 1) (list (car (first come)))))
(define (movable-at v i place) (and place (findf (lambda (m) (equal? (movable-place m) (take place 1))) (shown-slide-movables v i))))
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

(struct chosen-slide (shown index place words range)
  #:methods gen:presentable
  [(define (present-title x) (format "Slide ~a" (add1 (chosen-slide-index x))))
   (define (present-text x)
     (define-values (words range) (values (chosen-slide-words x) (chosen-slide-range x)))
     (cond [(not words) (shown-slide-text (chosen-slide-shown x) (chosen-slide-index x))]
           [(and range (< (car range) (cdr range) (add1 (string-length words)))) (substring words (car range) (cdr range))]
           [else words]))])
(define (slide-selection v i #:place [place #f] #:words [words (and place (shown-slide-words v i place))] #:range [range #f]) (chosen-slide v i place words range))
(define (slide-selection-name v)
  (cond [(chosen-slide? v) (shown-slide-name (chosen-slide-shown v) (chosen-slide-index v))] [(string? v) v] [else #f]))
(define ((of-chosen get) v) (and (chosen-slide? v) (get v)))
(define slide-selection-place (of-chosen chosen-slide-place))
(define slide-selection-words (of-chosen chosen-slide-words))
(define slide-selection-range (of-chosen chosen-slide-range))
(define slide-selection-picture? (of-chosen (lambda (c) (shown-slide-picture? (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c)))))
(define slide-selection-thing (of-chosen (lambda (c) (shown-slide-thing (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c)))))
(define slide-selection-cell?
  (of-chosen (lambda (c) (and (chosen-slide-place c) (shown-slide-next-cell (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c) #f) #t))))
(define slide-selection-shape (of-chosen (lambda (c) (and (chosen-slide-place c) (shown-slide-shape (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c))))))
(define (slide-selection-in s)
  (and (subject? s) (for/first ([p (in-list (subject-selection s))] #:when (and (presented? p) (chosen-slide? (presented-value p)))) (presented-value p))))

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
;; A point of the element as one of the slide, and how many of the slide's points a pixel is; or three #f.
(define (point-at el x y)
  (define b (element-bounds el))
  (define-values (left top fit) (slide-view-fit el (bounds-w b) (bounds-h b)))
  (if fit (values (/ (- x left) fit) (/ (- y top) fit) (/ 1 fit)) (values #f #f #f)))
(define reach 5)              ; pixels, that a thin line is easier to hit by, and a place to take hold of
;; The place of what is there, that drawn last, or #f: a shape, a picture, or in a table the cell.
(define (slide-view-shape-at el x y)
  (define-values (px py by) (point-at el x y))
  (and px
       (for/last ([f (in-list (slide-frames (nth (property el 'shown) (property el 'index))))]
                  #:when (hash-ref (frame-attrs f) 'place #f)
                  #:when (box-around? (frame-box f) px py (if (or (< (rect-w (frame-box f)) (* 2 reach by)) (< (rect-h (frame-box f)) (* 2 reach by))) (* reach by) 0)))
         (or (and (eq? (frame-kind f) 'table)
                  (for/first ([c (in-list (table-cell-boxes f))] #:when (box-around? (cdr c) px py 0)) (hash-ref (cell-attrs (car c)) 'place #f)))
             (hash-ref (frame-attrs f) 'place)))))

;; ---- what is chosen ---------------------------------------------------------------------------------

;; In the element's data. chosen: a place, or #f. moved: (cons movable box), the box that a drag or the arrows gave it, until the file was read again. held: while
;; the mouse is down, (vector x y movable sides box moving?): where that was, and what it has hold of.
(define (slide-view-chosen el) (its el 'chosen #f))
(define (slide-view-choose! el place)
  (put! el 'chosen place)
  (put! el 'moved #f)
  (invalidate! el '(paint)))
(define (its-movable el place) (let ([v (property el 'shown)]) (and v (< (property el 'index) (shown-slides-count v)) (movable-at v (property el 'index) place))))
;; As the file has it once it was told of a drag, which may not have been read again yet.
(define (movable-now el place)
  (define m (its-movable el place))
  (define moved (its el 'moved #f))
  (if (and m moved (equal? (movable-place (car moved)) (movable-place m))) (car moved) m))
(define (box-now el m) (let ([moved (its el 'moved #f)]) (if (and moved (equal? (movable-place (car moved)) (movable-place m))) (cdr moved) (movable-box m))))
(define (chosen-box el)      ; and whether it can be made another size
  (define place (slide-view-chosen el))
  (define m (movable-now el place))
  (define f (and place (not m) (shown-slide-shape (property el 'shown) (property el 'index) place)))
  (values (cond [m (box-now el m)] [f (frame-box f)] [else #f]) (and m (movable-resize? m))))
(define-values (line-ink grip-size) (values "#1a73e8" 8))
(define (paint-chosen el g left top fit)
  (define-values (b resize?) (chosen-box el))
  (when b
    (define-values (x y w h) (values (+ left (* fit (rect-x b))) (+ top (* fit (rect-y b))) (* fit (rect-w b)) (* fit (rect-h b))))
    (stroke-rect! g "#ffffff" 3 x y w h)
    (stroke-rect! g line-ink 1.5 x y w h)
    (when resize?
      (for ([at (in-list (frame-grips (rect x y w h) (* 4 reach)))])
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
  ((its el 'later (lambda () void)))
  (put! el 'later void)
  (define moved (its el 'moved #f))
  (when (and moved (not (equal? (cdr moved) (movable-box (car moved)))))
    ;; what comes next begins where this one ends, also before the file was read again
    (put! el 'moved (cons (struct-copy movable (car moved) [box (cdr moved)]) (cdr moved)))
    (run-callback! el 'on-box (car moved) (cdr moved))))

;; The arrows move what is chosen, with Shift its right and lower side; Option or Alt for a point at a time. It is told once they rest.
(define-values (key-step fine-step rest-ms) (values 6 1 500))
(define (nudge! el dx dy mods)
  (define m (movable-now el (slide-view-chosen el)))
  (define-values (size? step) (values (memq 'shift mods) (if (memq 'alt mods) fine-step key-step)))
  (when (and m (property el 'on-box) (or (not size?) (movable-resize? m)))
    (put! el 'moved (cons m (box-dragged (box-now el m) (cond [(not size?) '()] [(zero? dy) '(right)] [else '(bottom)]) (* step dx) (* step dy))))
    (invalidate! el '(paint))
    ((its el 'later (lambda () void)))
    (put! el 'later (call-after rest-ms (lambda () (box-told! el)))))
  #t)
(define (choose-next! el back?)
  (define all (map movable-place (hash-ref (slide-attrs (nth (property el 'shown) (property el 'index))) 'movables '())))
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
    [(and (memq key '(left right up down)) (andmap (lambda (m) (memq m '(shift alt))) mods))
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
  (cond [(not sides) #f] [(null? sides) 'grabbing] [(pair? (cdr sides)) 'crosshair] [(memq (car sides) '(left right)) 'col-resize] [else 'row-resize]))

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
    (unless (property el 'ground)
      (stroke-rect! g edge 1 x y its-w its-h)
      (paint-chosen el g x y fit))))

;; A wheel or two fingers go one slide on after so many pixels, and then no other for a moment, since fingers go on for long.
(define-values (wheel-far wheel-rest) (values 60 350))
(define (on-event el e)
  (define (go to) (run-callback! el 'on-go to) #t)
  (cond
    [(key-event? e)
     (and (eq? (event-type e) 'key-down)
          (or (and (slide-view-chosen el) (not (property el 'ground)) (on-chosen-key el (key-event-key e) (event-mods e)))
              ;; as the menu does them, where that does not get the keys first
              (and (shortcut? e) (not (property el 'ground))
                   (case (key-event-key e) [(#\c) (do-in-focus! 'copy)] [(#\x) (do-in-focus! 'cut)] [(#\v) (do-in-focus! 'paste)] [else #f]))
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
             (cond [(property el 'ground) (go 'next)]
                   [else (when (property el 'on-shape) (take-hold! el (event-x e) (event-y e))) #t]))]
       [(pointer-move) (and (its el 'held #f) (has-state? el 'pressed) (begin (drag! el (event-x e) (event-y e) (event-mods e)) #t))]
       [(pointer-up) (let-go! el (event-x e) (event-y e)) #f]
       [else #f])]
    [else #f]))

(define-element slide-canvas
  #:properties (properties [shown #f paint accessibility #:contract (or/c #f shown-slides?)]
                           [index 0 paint accessibility #:contract index/c]
                           [find "" paint #:contract string?]
                           [case? #f paint #:contract boolean?]
                           [ground #f paint #:contract (or/c #f 'black 'end)]
                           [on-shape #f #:contract (or/c #f (takes/c (-> (or/c #f list?) any)))]
                           [on-choose #f #:contract (or/c #f (takes/c (-> (or/c #f list?) any)))]
                           [on-delete void #:contract (takes/c (-> any))]
                           [on-box #f #:contract (or/c #f (takes/c (-> movable? rect? any)))]
                           [on-go #f #:contract (or/c #f (takes/c (-> symbol? any)))])
  #:content 'shown
  #:intrinsic (lambda (_el) (size 60 60))      ; it takes the room it is given
  #:paint paint-large
  #:hit (lambda (_el _x _y) #t)
  #:on-event on-event
  #:cursor cursor
  #:focusable? #t
  #:role 'image)

(define (slide-view v #:index [index 0] #:find [find ""] #:case? [case? #f] #:name [name "Slide"] #:grow [grow 1] #:ground [ground #f] #:on-shape [on-shape #f] #:on-choose [on-choose #f] #:on-box [on-box #f] #:on-delete [on-delete void] #:on-go on-go)
  (define el (slide-canvas v #:index index #:find find #:case? case? #:name name #:grow grow #:ground ground #:on-shape on-shape #:on-choose on-choose #:on-box on-box #:on-delete on-delete #:on-go on-go))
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
  (when (and moved (equal? (cdr moved) (movable-box (car moved)))) (put! el 'moved #f))
  (unless (= i at) (put! el 'chosen #f) (put! el 'moved #f))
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
