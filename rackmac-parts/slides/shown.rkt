#lang rackmac/part
;; The slides of a file as this part shows them (docs/SLIDES.md): what the library rackmac/slides read of it, with the pictures that were made of it. What is on a slide, by its
;; place from 0, and what of it is chosen, as commands are given it. Boxes are lists of the slide's points: left, top, width and height.
;;
;; A slide is always laid out in its own points and drawn as a picture as large as it shows, so lines end at the same words at every size.
(require racket/list racket/string rackmac/elements rackmac/shell rackmac/slides "steps.rkt")
(provide read->shown shown-slides? shown-slides-width shown-slides-height shown-slides-pictures shown-slides-small shown-slides-waiting set-shown-slides-waiting! shown-slides-views set-shown-slides-views!
         shown-slides-count shown-slide-title shown-slide-text shown-slide-said shown-slide-thing-said shown-slide-notes shown-slide-hidden? shown-slide-missing shown-slide-ratio shown-slide-name shown-slide-steps shown-slide-from shown-slides-text shown-slide-source shown-slide-place-of shown-slide-title? shown-slide-choosable shown-slide-at shown-slides-as-read shown-slide-notes-words shown-slide-words
         shown-slide-shape shown-slide-movables shown-slide-movable shown-slide-next-cell shown-slide-thing shown-slide-place-now shown-slide-come shown-slide-picture? shown-slides-changed!
         slide-selection slide-selection-in slide-selection-name slide-selection-place slide-selection-words slide-selection-range slide-selection-picture? slide-selection-thing slide-selection-cell? slide-selection-shape
         shown-slides-search slide->picture end-words shown-slide-picture-names shown-slide-find shown-slide-place-at shown-slide-link-at shown-slide-link-place shown-slide-shape-box
         shown-slide-looks shown-slide-stretches shown-slide-font-size)

;; read: what the library gave. small: the small pictures of slides, and waiting: who waits for one; only the window's thread uses these two. views: how many large ones are in
;; a window.
(struct shown-slides (read pictures small [waiting #:mutable] [views #:mutable]))
;; Of what a reader gave, or its sentence, which stays that.
(define (read->shown r) (if (slides-read? r) (shown-slides r (make-slide-pictures (slides-read-pictures r)) (make-hash) '() 0) r))
(define (shown-slides-width v) (slides-read-width (shown-slides-read v)))
(define (shown-slides-height v) (slides-read-height (shown-slides-read v)))
(define (slides-of v) (slides-read-slides (shown-slides-read v)))

(define (shown-slides-count v) (vector-length (slides-of v)))
(define (nth v i) (vector-ref (slides-of v) i))
(define (shown-slide-title v i) (string-join (string-split (slide-title (nth v i))) " "))
(define (shown-slide-text v i) (vector-ref (slides-read-texts (shown-slides-read v)) i))
;; For who hears a slide and does not see it: which one it is and all that is on it, and one thing on it that was chosen.
(define (shown-slide-said v i)
  (string-join (filter non-empty-string? (list (format "Slide ~a of ~a" (add1 i) (shown-slides-count v)) (vector-ref (slides-read-said (shown-slides-read v)) i))) ". "))
(define (shown-slide-thing-said v i place)
  (define f (and place (shown-slide-shape v i place)))
  (define-values (its words) (values (if f (frame-attrs f) (hasheq)) (string-trim (or (shown-slide-words v i place) ""))))
  (define alt (string-trim (hash-ref its 'alt "")))
  (define kind (case (and f (frame-kind f)) [(image) "Picture"] [(table) "Table"] [(title) "Title"] [else (cond [(hash-ref its 'chart #f) "Chart"] [(string=? words "") "Shape"] [else "Text"])]))
  (string-append (string-join (cons kind (filter non-empty-string? (list words alt))) ": ") ", selected"))
(define (shown-slide-notes v i) (vector-ref (slides-read-notes (shown-slides-read v)) i))
(define (shown-slide-hidden? v i) (and (hash-ref (slide-attrs (nth v i)) 'hidden? #f) #t))
(define (shown-slide-missing v i) (hash-ref (slides-read-missing (shown-slides-read v)) (slide-id (nth v i)) '()))
(define (shown-slide-name v i) (hash-ref (slide-attrs (nth v i)) 'part ""))       ; "" for one that is damaged
;; What comes one after the other on a slide in a show. Of a note's slides also where the text of one starts, and which one a place in the note belongs to.
(define (shown-slide-steps v i) (slide-step-count (nth v i)))
(define (shown-slide-from v i) (hash-ref (slide-attrs (nth v i)) 'from 0))
;; The text of the note they were made of. What of it a shape is made of (rackmac/slides, note-slides), and the shape with that source, or #f. choosable: the places that Tab goes to.
(define (shown-slides-text v) (if (zero? (shown-slides-count v)) "" (hash-ref (slide-attrs (nth v 0)) 'text "")))
(define (shown-slide-source v i place) (shape-says v i place 'source))
(define (shown-slide-place-of v i source)
  (define (its? f) (equal? (hash-ref (frame-attrs f) 'source #f) source))
  (for/or ([f (in-list (slide-frames (nth v i)))])
    (cond [(its? f) (hash-ref (frame-attrs f) 'place #f)]
          [(eq? (frame-kind f) 'table) (let ([c (findf its? (table-cell-frames f))]) (and c (hash-ref (frame-attrs c) 'place #f)))]
          [else #f])))
(define (shown-slide-title? v i place) (let ([f (shown-slide-shape v i place)]) (and f (eq? (frame-kind f) 'title))))
(define (shown-slide-choosable v i) (hash-ref (slide-attrs (nth v i)) 'choosable (lambda () (map movable-place (shown-slide-movables v i)))))
(define (shown-slide-at v place) (slide-at-place (shown-slides-read v) place))
(define (shown-slides-as-read v) (and (shown-slides? v) (shown-slides-read v)))
(define (shown-slide-notes-words v i) (hash-ref (slide-attrs (nth v i)) 'notes-words ""))
(define (shown-slide-shape v i place)
  (define frames (slide-frames (nth v i)))
  (or (findf (lambda (f) (equal? (hash-ref (frame-attrs f) 'place #f) place)) frames)
      (for*/first ([f (in-list frames)] #:when (inside? place f)
                   [c (in-list (table-cell-frames f))] #:when (equal? (hash-ref (frame-attrs c) 'place #f) place))
        c)))
(define (shown-slide-next-cell v i place back?)
  (define places
    (for/first ([f (in-list (slide-frames (nth v i)))] #:when (inside? place f))
      (filter values (map (lambda (c) (hash-ref (frame-attrs c) 'place #f)) (table-cell-frames f)))))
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
  (define-values (n places) (values (shown-slides-count new) (for/hash ([s (in-vector (slides-of old))] [i (in-naturals)]) (values (hash-ref (slide-attrs s) 'part i) i))))
  (define small (shown-slides-small old))
  (for ([i (in-range n)])
    (define s (nth new i))
    (define before (hash-ref places (hash-ref (slide-attrs s) 'part #f) #f))
    (when (and before (looks-the-same? (nth old before) s))
      (for ([(key kept) (in-hash small)] #:when (and (= (car key) before) (cdr kept))) (hash-set! (shown-slides-small new) (cons i (cdr key)) kept)))))
;; But for its number, which changes when one before it comes or goes, and shows only where the slide says it, and for where it is in a note.
(define (looks-the-same? a b)
  (define (rest-of s) (hash-remove (hash-remove (hash-remove (slide-attrs s) 'number) 'from) 'text))
  (and (equal? (slide-frames a) (slide-frames b)) (equal? (rest-of a) (rest-of b))))
(define (shown-slide-ratio v) (/ (shown-slides-width v) (shown-slides-height v)))

;; ---- what is chosen ---------------------------------------------------------------------------------

;; What commands and Copy are given: the slide, and of what is chosen on it the place, or #f. words, range: the letters there, and which of them, as while they are
;; typed in. As a text it is those, or the slide's.
(struct chosen-slide (shown index place words range))
(define (slide-selection v i #:place [place #f] #:words [words (and place (shown-slide-words v i place))] #:range [range #f])
  (chosen-value (format "Slide ~a" (add1 i))
          (lambda ()
            (cond [(not words) (shown-slide-text v i)]
                  [(and range (< (car range) (cdr range) (add1 (string-length words)))) (substring words (car range) (cdr range))]
                  [else words]))
          (chosen-slide v i place words range)))
;; The one that a command's context is about, or #f.
(define (slide-selection-in ctx) (chosen-value-in ctx chosen-slide?))
;; Each of these takes such a value, or what is in it, as slide-selection-in gives it; and gives #f for any other.
(define ((of-chosen get) v) (let ([c (if (chosen-slide? v) v (chosen-value-data v chosen-slide?))]) (and c (get c))))
(define slide-selection-place (of-chosen chosen-slide-place))
(define slide-selection-words (of-chosen chosen-slide-words))
(define slide-selection-range (of-chosen chosen-slide-range))
(define slide-selection-name-of (of-chosen (lambda (c) (shown-slide-name (chosen-slide-shown c) (chosen-slide-index c)))))
(define (slide-selection-name v) (if (string? v) v (slide-selection-name-of v)))      ; the slide's name; of a name, itself
(define slide-selection-picture? (of-chosen (lambda (c) (shown-slide-picture? (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c)))))
(define slide-selection-thing (of-chosen (lambda (c) (shown-slide-thing (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c)))))
(define slide-selection-cell?      ; one of a table
  (of-chosen (lambda (c) (and (chosen-slide-place c) (shown-slide-next-cell (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c) #f) #t))))
(define slide-selection-shape (of-chosen (lambda (c) (and (chosen-slide-place c) (shown-slide-shape (chosen-slide-shown c) (chosen-slide-index c) (chosen-slide-place c))))))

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
;; step: how far a show is on the slide, or #f for all that is on it.
(define (slide->picture v i wide picture-of find [hints? #f] #:step [step #f])
  (define scale (/ wide (shown-slides-width v)))
  (define whole? #t)
  (define picture
    (render-picture (inexact->exact (ceiling (shown-slides-width v))) (inexact->exact (ceiling (shown-slides-height v)))
                    (lambda (g)
                      (paint-slide! g (if step (slide-up-to (nth v i) step) (nth v i)) (shown-slides-width v) (shown-slides-height v) #:find find #:hints? hints?
                                    #:picture-of (lambda (name points)
                                                   (define-values (p all?) (picture-of name (* scale points)))
                                                   (unless all? (set! whole? #f))
                                                   p)))
                    #:scale scale))
  (values picture whole?))

(define end-words "End of the slide show. Press Escape to leave it.")
(define (shown-slide-movable v i place) (movable-at v i place))
(define (shown-slide-picture-names v i) (slide-picture-names (nth v i)))
(define (shown-slide-find words case?) (finder words case?))
(define (shown-slide-shape-box v i place) (let ([f (shown-slide-shape v i place)]) (and f (frame-box-list f))))
(define (shown-slide-looks v i place) (let ([f (shown-slide-shape v i place)]) (if f (hash-ref (frame-attrs f) 'looks '()) '())))
(define (shown-slide-stretches v i place) (append-map paragraph-look-stretches (shown-slide-looks v i place)))
(define (shown-slide-font-size v i place)
  (define f (shown-slide-shape v i place))
  (if f (frame-font-size f) 18.0))
(define reach 5)
(define (shown-slide-place-at v i px py by)
  (for/last ([f (in-list (slide-frames (nth v i)))]
             #:when (hash-ref (frame-attrs f) 'place #f)
             #:do [(define b (frame-box-list f))]
             #:when (box-around? b px py (if (or (< (third b) (* 2 reach by)) (< (fourth b) (* 2 reach by))) (* reach by) 0)))
    (or (and (eq? (frame-kind f) 'table)
             (for/first ([c (in-list (table-cell-frames f))] #:when (box-around? (frame-box-list c) px py 0)) (hash-ref (frame-attrs c) 'place #f)))
        (hash-ref (frame-attrs f) 'place))))
(define (shown-slide-link-at v i px py) (slide-link-at (nth v i) px py))
(define (shown-slide-link-place v i target)
  (define count (shown-slides-count v))
  (cond [(symbol? target) (let ([to (show-step i target #:count count #:hidden? (lambda (k) (shown-slide-hidden? v k)))]) (and (exact-integer? to) to))]
        ;; of a .pptx file by the slide's name in it, of the others by its number
        [(and (pair? target) (exact-integer? (second target))) (and (<= 1 (second target) count) (sub1 (second target)))]
        [(pair? target) (for/first ([k (in-range count)] #:when (string=? (shown-slide-name v k) (second target))) k)]
        [else #f]))
