#lang racket/base
;; The drawings of a .docx document (rackmac-docx/drawings.rkt) as pictures: laid out as a slide of its own, with the outlines that slides have, and painted by
;; slide-paint.rkt. A text view shows things only in a line of the text and not at a place on the page (rally #537), so a drawing stands where it is anchored; one that
;; has a place of its own and is nothing but text boxes is then only as high as its words, as no room was kept for it in the text.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/draw.rkt" picture? render-picture)
         "../rackmac-docx/drawings.rkt" (only-in "../rackmac-flow/main.rkt" atom empty-flow-doc make-flow-doc para para-content run run-marks run-text)
         "../rackmac-pptx/geometry.rkt" "../rackmac-slides/main.rkt" "../rackmac-slides/placing.rkt" "slide-paint.rkt" "slide-text.rkt")
(provide
 (contract-out
  ;; Its picture, how wide and high it is in pixels, no larger than widest by tallest, and its words. #f when nothing of it can be drawn. picture-of: a picture's
  ;; bytes, and how wide it is drawn, in points -> the picture, or #f.
  [draw-word-drawing (-> drawing? (>/c 0) (>/c 0) (or/c 1 2) #:picture-of (-> bytes? real? (or/c #f picture?)) (or/c #f (list/c picture? (>/c 0) (>/c 0) string?)))]))

(define (draw-word-drawing d widest tallest scale #:picture-of read-picture)
  (define pictures (make-hasheq))
  (define (picture-of bytes wide) (hash-ref! pictures bytes (lambda () (read-picture bytes wide))))
  (define its (or (boxes-alone d) d))
  (define frames (append-map (lambda (s) (frames-of s values picture-of)) (drawing-shapes its)))
  (cond
    ;; a picture that cannot be read says less than the name of what it is
    [(andmap (lambda (f) (hash-ref (frame-attrs f) 'instead #f)) frames) #f]
    [else
     (define beside (ceiling (apply max 0 (map half-line frames))))
     (define (long v) (max 1 (inexact->exact (ceiling (+ v (* 2 beside))))))
     (define-values (w h) (values (long (drawing-width its)) (long (drawing-height its))))
     (define factor (min 4/3 (/ widest w) (/ tallest h)))        ; pixels to a point
     (define moved (for/list ([f (in-list frames)]) (let ([b (frame-box f)]) (struct-copy frame f [box (rect (+ beside (rect-x b)) (+ beside (rect-y b)) (rect-w b) (rect-h b))]))))
     (list (render-picture w h #:scale (* scale factor)
                           (lambda (g) (paint-slide! g (slide 0 'blank moved empty-flow-doc (hasheq)) w h #:picture-of picture-of)))
           (* factor w) (* factor h) (words-of (drawing-shapes its)))]))

(define (words-of shapes)
  (define all
    (let in ([s shapes])
      (cond [(list? s) (append-map in s)] [(shape-group? s) (in (shape-group-shapes s))] [(shape-body s) (list (car (body-words (shape-body s))))] [else '()])))
  (string-normalize-spaces (string-replace (string-join all " ") "\uFFFC" "")))

;; How far a line and its arrows go beyond the outline.
(define (half-line f)
  (define l (hash-ref (frame-attrs f) 'line #f))
  (if l (min 8 (* (vector-ref l 0) (if (or (vector-ref l 3) (vector-ref l 4)) 2 1/2))) 0))

;; ---- shapes -----------------------------------------------------------------------------------------

;; to-drawing: from the lengths of the group that it is in to those of the drawing.
(define (frames-of s to-drawing picture-of)
  (define (placed p) (to-drawing (place (spot-x p) (spot-y p) (spot-w p) (spot-h p) (spot-degrees p) (spot-flip-h? p) (spot-flip-v? p))))
  (cond
    [(shape-group? s)
     (define inner (apply in-group (placed (shape-group-spot s)) (shape-group-room s)))
     (append-map (lambda (s) (frames-of s inner picture-of)) (shape-group-shapes s))]
    [else (frames-at s (placed (shape-spot s)) picture-of)]))

(define (frames-at s p picture-of)
  (define-values (w h) (values (place-w p) (place-h p)))
  (define box (rect (place-x p) (place-y p) w h))
  (define form (shape-form s))
  (define out
    (case (first form)
      [(named) (preset-outline (second form) w h (adjustments (third form)))]
      [(own) (custom-outline (second form) w h)]
      [else #f]))
  (define plain (if out (outline-steps out) (for/list ([one (in-list (second form))]) (cons (car one) (for/list ([v (in-list (cdr one))] [i (in-naturals)]) (* v (if (even? i) w h)))))))
  (define-values (degrees flip-h? flip-v?) (values (place-degrees p) (and (place-flip-h? p) #t) (and (place-flip-v? p) #t)))
  (define steps (turned-steps plain w h degrees flip-h? flip-v?))
  (define look (hasheq 'outline steps 'fill (and (not (and out (outline-open? out))) (shape-fill s)) 'line (shape-line s)))
  (define picture (shape-picture s))
  (define its (shape-body s))
  (cond
    [picture
     (define turn (and (or flip-h? flip-v? (not (zero? degrees))) (list degrees flip-h? flip-v?)))
     (list (if (picture-of (first picture) (max 1 w))
               (frame 0 'image box (first picture) (hash-set* look 'fill #f 'crop (second picture) 'turn turn))
               (frame 0 'shape box empty-flow-doc (hasheq 'instead "Picture"))))]
    [its
     (define blocks (blocks-of its (min w 4000) (min h 4000)))
     (define-values (l t r b) (apply values (body-insets its)))
     (define-values (tx ty tw th) (apply values (if out (outline-text out) (list 0 0 w h))))
     (define-values (room turn) (turned-room w h (list (+ tx l) (+ ty t) (max 1.0 (- tw l r)) (max 1.0 (- th t b))) degrees degrees (body-turn its)))
     (list (frame 0 'shape box (make-flow-doc blocks)
                  (let ([look (hash-set* look 'text-box room 'anchor (body-anchor its) 'wrap? (not (body-fits? its)) 'fit (vector 1.0 0.0 #t))]) (if turn (hash-set look 'text-turn turn) look))))]
    [(or (hash-ref look 'fill) (hash-ref look 'line)) (list (frame 0 'shape box empty-flow-doc look))]
    [else '()]))

;; ---- a drawing that is only text boxes ----------------------------------------------------------------

;; One that floats over the page, as its boxes below each other, each as high as its words; #f for any other. room is what its place on the page would give it.
(define (boxes-alone d)
  (define all
    (let in ([s (drawing-shapes d)] [to values])
      (append* (for/list ([s (in-list s)])
                 (define p (if (shape? s) (shape-spot s) (shape-group-spot s)))
                 (define at (to (place (spot-x p) (spot-y p) (spot-w p) (spot-h p) (spot-degrees p) (spot-flip-h? p) (spot-flip-v? p))))
                 (cond [(shape-group? s) (in (shape-group-shapes s) (apply in-group at (shape-group-room s)))]
                       [(or (shape-body s) (shape-fill s) (shape-line s) (shape-picture s)) (list (cons s at))]
                       [else '()])))))
  (define (box? one)
    (define its (shape-body (car one)))
    (define form (shape-form (car one)))
    (and its (not (body-fits? its)) (zero? (body-turn its)) (zero? (place-degrees (cdr one))) (eq? (first form) 'named) (equal? (second form) "rect")))
  (define ordered (sort all < #:key (lambda (one) (place-y (cdr one)))))
  (define below? (for/and ([a (in-list ordered)] [b (in-list (if (pair? ordered) (cdr ordered) '()))]) (<= (+ (place-y (cdr a)) (place-h (cdr a))) (+ 1 (place-y (cdr b))))))
  (cond
    [(and (drawing-floats? d) (pair? all) (andmap box? all) below?)
     (define gap 6)
     (define-values (shapes high)
       (for/fold ([shapes '()] [y 0] #:result (values (reverse shapes) (max 1 (- y gap)))) ([one (in-list ordered)])
         (define-values (s p) (values (car one) (cdr one)))
         (define its (shape-body s))
         (define-values (l t r b) (apply values (body-insets its)))
         (define words (set-text-height (set-blocks (blocks-of its (place-w p) (place-h p)) #:room (max 1.0 (- (place-w p) l r)))))
         (define h (+ t b words))
         (values (cons (struct-copy shape s [spot (spot (place-x p) y (place-w p) h 0 #f #f)]) shapes) (+ y h gap))))
     (drawing (drawing-width d) high #t shapes)]
    [else #f]))

;; ---- words ------------------------------------------------------------------------------------------

;; Their paragraphs as slide-text.rkt lays them out, without the empty ones at the end. w, h: of the box.
(define (blocks-of its w h)
  (define-values (text settings) (values (car (body-words its)) (cdr (body-words its))))
  (define blocks (paragraphs text settings 1))
  (cond
    [(body-fits? its)      ; as large as there is room for
     (define t (set-blocks blocks #:room #f))
     (paragraphs text settings (max 0.05 (* 0.98 (min (/ w (max 1 (set-text-width t))) (/ h (max 1 (set-text-height t)))))))]
    [else blocks]))

(define letter-keys '(bold italic underline strike word-font word-size word-color word-highlight word-caps word-position word-hidden word-object word-break deleted))
;; times: how many times as large as they say.
(define (paragraphs text settings times)
  (define by-start (sort settings < #:key first))
  (define (said-at at) (for/hasheq ([s (in-list by-start)] #:when (and (symbol? (third s)) (<= (first s) at) (< at (second s)))) (values (third s) (fourth s))))
  (define cuts (sort (remove-duplicates (append* (list 0 (string-length text)) (for/list ([s (in-list settings)] #:when (memq (third s) letter-keys)) (list (first s) (second s))))) <))
  (define (its-runs from to)
    (define places (append (list from) (filter (lambda (c) (< from c to)) cuts) (list to)))
    (for*/list ([(a b) (in-parallel (in-list places) (in-list (cdr places)))] #:when (< a b) [said (in-value (said-at a))] [shown (in-value (letters (substring text a b) said))] #:unless (string=? shown ""))
      (run shown (marks-of said times))))
  (define all
    (let loop ([from 0] [at 0] [id 1])
      (cond
        [(>= at (string-length text)) '()]
        [(and (char=? (string-ref text at) #\newline) (not (eq? (hash-ref (said-at at) 'word-break #f) 'line)))
         (define said (said-at at))
         (cons (para id (paragraph-look said times) 'body (lines-in (its-runs from at))) (loop (add1 at) (add1 at) (add1 id)))]
        [else (loop from (add1 at) id)])))
  (define filled (dropf-right all (lambda (p) (null? (para-content p)))))
  (if (null? filled) all filled))
;; A line break is an inline of its own.
(define (lines-in runs)
  (append* (for/list ([r (in-list runs)])
             (filter values (add-between (for/list ([s (in-list (string-split (run-text r) "\n" #:trim? #f))]) (and (not (string=? s "")) (run s (run-marks r)))) (atom 'break #f "\n" (run-marks r)))))))
(define (letters s said)
  (define object (hash-ref said 'word-object #f))
  (cond [(or (hash-ref said 'word-hidden #f) (hash-ref said 'deleted #f) (eq? (hash-ref said 'word-break #f) 'page)) ""]
        [object (if (memq (first object) '(footnote endnote)) "" (string-append "[" (second object) "]"))]
        [(hash-ref said 'word-caps #f) (string-upcase s)]
        [else s]))
(define (marks-of said times)
  (for/fold ([m (hasheq 'size (* times (or (hash-ref said 'word-size #f) 10)) 'color (or (hash-ref said 'word-color #f) "#000000"))])
            ([key (in-list '(bold italic underline strike word-font word-highlight word-position))] [name (in-list '(bold italic underline strike font highlight script))])
    (define v (hash-ref said key #f))
    (if v (hash-set m name v) m)))
(define (paragraph-look said times)
  (define (points key) (* 3/4 (or (hash-ref said key #f) 0)))
  (define spacing (hash-ref said 'word-line-spacing #f))
  (define number (hash-ref said 'word-number #f))
  (define marks (marks-of said times))
  (hasheq 'align (hash-ref said 'align 'left) 'size (hash-ref marks 'size) 'margin (max 0 (points 'indent-start)) 'indent (points 'indent-first)
          'before (cons 'points (points 'space-before)) 'after (cons 'points (points 'space-after))
          'tab-step 36 'tabs (for/list ([t (in-list (hash-ref said 'word-tabs '()))] #:when (second t)) (cons (/ (second t) 20) (case (first t) [("center") 'center] [("right" "end" "decimal") 'right] [else 'left])))
          'line (cond [(not spacing) '(part . 1.0)]
                      [(equal? (second spacing) "auto") (cons 'part (/ (first spacing) 240))]
                      [(equal? (second spacing) "exact") (cons 'points (/ (first spacing) 20))]
                      [else '(part . 1.0)])
          'bullet (and number (not (string=? (third number) "")) (vector (third number) (hash-ref marks 'font #f) (hash-ref marks 'color) 1))))
