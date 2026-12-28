#lang racket/base
;; .pptx files as slides to look at (docs/SLIDES.md): what the library rackmac/slides (slides.rkt) offers. The slides part draws them.
;; Nothing here reads or writes a file.
;;
;; A slide is always laid out in its own points and drawn as a picture as large as it shows, so lines end at the same words at every size.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" menu?)
         (only-in "../rally/rally/draw.rkt" picture? render-picture)
         (only-in "../rally/rally/element.rkt" element-descendants element-root-of has-state? root-focused)
         (only-in "../rackmac-flow/main.rkt" cell-attrs cell-children make-flow-doc flow-loss-node flow-loss-what flow-loss-detail flow-text flow-doc-blocks node-attrs)
         "../rackmac-slides/main.rkt" "../rackmac-pptx/main.rkt" (only-in "../rackmac-docx/signature.rkt" signature-lost)
         "../rackmac-kernel/presentation.rkt" "../rackmac-kernel/presented.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "elsewhere.rkt" "slide-frame.rkt" "slide-paint.rkt" "slide-pictures.rkt" (only-in "slide-steps.rkt" show-step))
(define index/c exact-nonnegative-integer?)
(define box/c (list/c real? real? real? real?))
(provide
 (rename-out [presentation? slide-file?] [presentation-count slide-file-count]) shown-slides?
 shown-slides-width shown-slides-height shown-slides-pictures shown-slides-small shown-slides-waiting set-shown-slides-waiting! shown-slides-views set-shown-slides-views!
 movable? movable-place movable-resize? movable-ratio?
 slide-keyboard-in?
 (all-from-out "slide-pictures.rkt") paint-words! end-words
 (contract-out
  [bytes->slide-file (-> bytes? (or/c string? presentation?))]        ; quick; or why it cannot be opened
  [slide-file->bytes (-> presentation? bytes?)]
  [slide-file-held (-> presentation? (or/c #f (list/c string? boolean?)))]     ; why it opens to be read, and whether it can be changed all the same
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
  [shown-slides-search (->* (shown-slides? string? #:from index/c) (#:case? boolean? #:back? boolean?) (or/c #f index/c))]
  ;; A slide so many device pixels wide, and whether it has all its pictures.
  [slide->picture (->* (shown-slides? index/c real? (-> any/c real? (values (or/c #f picture?) boolean?)) (or/c #f (-> string? list?))) (boolean?) (values picture? boolean?))]
  [shown-slide-picture-names (-> shown-slides? index/c list?)]
  [shown-slide-find (-> string? boolean? any/c)]
  ;; The place of what is at a point of the slide, or #f.
  [shown-slide-place-at (-> shown-slides? index/c real? real? real? (or/c #f list?))]
  [shown-slide-link-at (-> shown-slides? index/c real? real? (or/c #f (cons/c (or/c string? symbol? list?) string?)))]      ; the link at a point of the slide: where it leads, and its words
  ;; The slide that such a link leads to from the slide at a place, or #f when it leads out of the presentation or to a slide that is gone.
  [shown-slide-link-place (-> shown-slides? index/c (or/c string? symbol? list?) (or/c #f index/c))]
  [shown-slide-shape-box (-> shown-slides? index/c list? (or/c #f box/c))]
  [shown-slide-looks (-> shown-slides? index/c list? list?)]
  [shown-slide-stretches (-> shown-slides? index/c list? list?)]
  [shown-slide-font-size (-> shown-slides? index/c list? real?)]
  [shown-slide-movable (-> shown-slides? index/c (or/c #f list?) (or/c #f movable?))]
  [movable-box-of (-> movable? box/c)]
  [slide-box (-> real? real? real? real? rect?)]
  [slide-grips (-> box/c real? (listof (list/c list? real? real?)))]
  [slide-grip-under (-> box/c real? real? (>=/c 0) (or/c #f (listof (or/c 'left 'right 'top 'bottom))))]
  [slide-box-dragged (->* (box/c (listof (or/c 'left 'right 'top 'bottom)) real? real?) (#:ratio? any/c) box/c)]))

;; ---- reading ----------------------------------------------------------------------------------------

(define (bytes->slide-file bytes)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a presentation was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not a .pptx file.")])
    (open-presentation bytes)))
(define slide-file->bytes presentation-bytes)
(define (slide-file-held p) (and (presentation-signed? p) (list signature-lost #t)))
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
                missing (make-slide-pictures (hash-ref (deck-meta d) 'pictures (hash))) (make-hash) '() 0))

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

(define end-words "End of the slide show. Press Escape to leave it.")
(define (box->list b) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
(define (list->box b) (apply rect b))
(define (slide-box x y w h) (rect x y w h))
(define (movable-box-of m) (box->list (movable-box m)))
(define (shown-slide-movable v i place) (movable-at v i place))
(define (shown-slide-picture-names v i) (slide-picture-names (nth v i)))
(define (shown-slide-find words case?) (finder words case?))
(define (shown-slide-shape-box v i place) (let ([f (shown-slide-shape v i place)]) (and f (box->list (frame-box f)))))
(define (shown-slide-looks v i place) (let ([f (shown-slide-shape v i place)]) (if f (hash-ref (frame-attrs f) 'looks '()) '())))
(define (shown-slide-stretches v i place) (append-map paragraph-look-stretches (shown-slide-looks v i place)))
(define (shown-slide-font-size v i place)
  (define f (shown-slide-shape v i place))
  (define blocks (and f (flow-doc-blocks (frame-content f))))
  (if (and blocks (pair? blocks)) (hash-ref (node-attrs (car blocks)) 'size 18.0) 18.0))
(define reach 5)
(define (shown-slide-place-at v i px py by)
  (for/last ([f (in-list (slide-frames (nth v i)))]
             #:when (hash-ref (frame-attrs f) 'place #f)
             #:when (box-around? (frame-box f) px py (if (or (< (rect-w (frame-box f)) (* 2 reach by)) (< (rect-h (frame-box f)) (* 2 reach by))) (* reach by) 0)))
    (or (and (eq? (frame-kind f) 'table)
             (for/first ([c (in-list (table-cell-boxes f))] #:when (box-around? (cdr c) px py 0)) (hash-ref (cell-attrs (car c)) 'place #f)))
        (hash-ref (frame-attrs f) 'place))))
(define (shown-slide-link-at v i px py) (slide-link-at (nth v i) px py))
(define (shown-slide-link-place v i target)
  (define count (shown-slides-count v))
  (cond [(symbol? target) (let ([to (show-step i target #:count count #:hidden? (lambda (k) (shown-slide-hidden? v k)))]) (and (exact-integer? to) to))]
        ;; of a .pptx file by the slide's name in it, of the others by its number
        [(and (pair? target) (exact-integer? (second target))) (and (<= 1 (second target) count) (sub1 (second target)))]
        [(pair? target) (for/first ([k (in-range count)] #:when (string=? (shown-slide-name v k) (second target))) k)]
        [else #f]))
(define (slide-grips b near) (frame-grips (list->box b) near))
(define (slide-grip-under b x y reach) (grip-under (list->box b) x y reach))
(define (slide-box-dragged b sides dx dy #:ratio? [ratio? #f]) (box->list (box-dragged (list->box b) sides dx dy #:ratio? ratio?)))
;; Also while a menu is open that was asked for there, or one of the menu bar's: what is chosen in it is about these words.
(define (slide-keyboard-in? el)
  (define root (element-root-of el))
  (define all (element-descendants el))
  (define focused (and root (root-focused root)))
  (or (for/or ([e (in-list (cons el all))]) (has-state? e 'menu))
      (and focused (or (eq? focused el) (memq focused all) (menu? focused)) #t)))
