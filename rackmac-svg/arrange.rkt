#lang racket/base
;; Changes to several things of a drawing at once: moved together, lined up, put in front, grouped, and connected by lines. Pure. For edit.rkt, whose contracts say what
;; others may use. What gives other places to things gives the new places of those it was about too.
(require racket/list racket/match racket/math racket/string (only-in "drawing.rkt" drawing-height drawing-width) "changes.rkt" "source.rkt" "style.rkt" "things.rkt" "tree.rkt" "values.rkt")
(provide (all-defined-out))

(define gone "That is not in the drawing any more.")
(define (place<? a b) (and (before? a b) #t))
;; In the file's order, without what is in another of them.
(define (own-places places) (let ([all (remove-duplicates places)]) (sort (filter (lambda (p) (not (ormap (lambda (q) (inside? p q)) all))) all) place<?)))

;; ---- together ---------------------------------------------------------------------------------------

;; moves: (list place from to) of each, boxes, or two ends of a line.
(define (things-with-moves v moves)
  (define along (map first moves))
  (define name! (namer v))
  (changed v (all-changes (for/list ([m (in-list moves)])
                            (match-define (list place from to) m)
                            (if (pair? (car from)) (line-changes v place from to along name!) (box-changes v place from to))))))

;; Whether its ends follow what they are attached to, so that it is not moved itself.
(define (follows? v place) (let ([p (named v place)]) (and p (own-ends p) (or (attr p 'data-from) (attr p 'data-to)) #t)))
(define (shifted v place dx dy)
  (define ends (thing-ends v place))
  (define (by c) (cons (+ (car c) dx) (+ (cdr c) dy)))
  (define box (thing-box v place))
  (if ends (list place ends (map by ends)) (list place box (match-let ([(list l t r b) box]) (list (+ l dx) (+ t dy) (+ r dx) (+ b dy))))))
(define (around boxes) (list (apply min (map first boxes)) (apply min (map second boxes)) (apply max (map third boxes)) (apply max (map fourth boxes))))

;; Those attached to what goes stay, and end where they ended.
(define (things-without-all v places) (changed v (all-changes (map (lambda (p) (delete-changes v p)) (own-places places)))))

;; how: 'left, 'center, 'right, 'top, 'middle or 'bottom, of them all or, when it is one, of the drawing; 'across or 'down for the same room between them.
(define (things-with-alignment v places how)
  (define its (filter (lambda (p) (and (thing-box v p) (not (follows? v p)))) (own-places places)))
  (define boxes (map (lambda (p) (thing-box v p)) its))
  (cond
    [(null? its) "There is nothing here to line up."]
    [(memq how '(across down))
     (define-values (from to) (if (eq? how 'across) (values first third) (values second fourth)))
     (define in-order (sort (map cons its boxes) < #:key (lambda (c) (+ (from (cdr c)) (to (cdr c))))))
     (cond
       [(< (length its) 3) "Choose three things or more."]
       [else
        (define all (around boxes))
        (define room (/ (- (to all) (from all) (for/sum ([b (in-list boxes)]) (- (to b) (from b)))) (sub1 (length its))))
        (define-values (moves _end)
          (for/fold ([moves '()] [at (from all)]) ([c (in-list in-order)])
            (define by (- at (from (cdr c))))
            (values (cons (if (eq? how 'across) (shifted v (car c) by 0) (shifted v (car c) 0 by)) moves) (+ at (- (to (cdr c)) (from (cdr c))) room))))
        (things-with-moves v moves)])]
    [else
     (define d (things-drawing v))
     (match-define (list L T R B) (if (= (length its) 1) (list 0.0 0.0 (drawing-width d) (drawing-height d)) (around boxes)))
     (things-with-moves v
       (for/list ([p (in-list its)] [box (in-list boxes)])
         (match-define (list l t r b) box)
         (case how
           [(left) (shifted v p (- L l) 0)] [(center) (shifted v p (/ (- (+ L R) l r) 2) 0)] [(right) (shifted v p (- R r) 0)]
           [(top) (shifted v p 0 (- T t))] [(middle) (shifted v p 0 (/ (- (+ T B) t b) 2))] [else (shifted v p 0 (- B b))])))]))

;; ---- from the back to the front ---------------------------------------------------------------------

(define (holder place) (drop-right place 1))
(define (all-in-one? places) (and (pair? places) (for/and ([p (in-list places)]) (and (pair? p) (equal? (holder p) (holder (car places)))))))
(define not-in-one "These are in different groups.")
;; how: 'front, 'back, 'forward or 'backward. The things that are drawn change places in the file; what else stands between them stays.
(define (things-with-order v places how)
  (define its (own-places places))
  (cond
    [(not (all-in-one? its)) (values not-in-one places)]
    [else
     (define in (holder (car its)))
     (define all (sort (for/list ([p (in-list (things-parts v))] #:when (and (pair? (part-place p)) (equal? (holder (part-place p)) in))) (part-place p)) place<?))
     (define (its? p) (member p its))
     ;; each goes past the next one that does not go along
     (define (forward l) (match l [(list (? its? a) ..1 b more ...) (cons b (append a (forward more)))] [(cons a more) (cons a (forward more))] ['() '()]))
     (define new
       (case how
         [(front) (append (filter-not its? all) (filter its? all))]
         [(back) (append (filter its? all) (filter-not its? all))]
         [(forward) (forward all)]
         [else (reverse (forward (reverse all)))]))
     (define (bytes-at p) (let ([s (spot-of v p)]) (subbytes (things-bytes v) (spot-from s) (spot-to s))))
     (values (changed v (for/list ([slot (in-list all)] [p (in-list new)] #:unless (equal? slot p)) (let ([s (spot-of v slot)]) (list (spot-from s) (spot-to s) (bytes-at p)))))
             (for/list ([slot (in-list all)] [p (in-list new)] #:when (its? p)) slot))]))

;; ---- groups -----------------------------------------------------------------------------------------

(define (things-grouped v places)
  (define its (own-places places))
  (cond
    [(< (length its) 2) (values "Choose two things or more." places)]
    [(not (all-in-one? its)) (values not-in-one places)]
    [else
     (define bs (things-bytes v))
     (define g (string->bytes/latin-1 (string-append (prefix-of v) "g")))
     (define-values (others top) (split-at-right its 1))
     (define s (spot-of v (car top)))
     (define moved (map (lambda (p) (let ([s (spot-of v p)]) (subbytes bs (spot-from s) (spot-to s)))) others))
     (define new
       (changed v (append (map (lambda (p) (whole-line v (spot-of v p))) others)
                          (list (list (spot-from s) (spot-from s) (apply bytes-append #"<" g #" data-rackmac=\"group\">" moved)) (list (spot-to s) (spot-to s) (bytes-append #"</" g #">"))))))
     (values new (list (append (holder (car top)) (list (- (last (car top)) (length others))))))]))

(define (thing-group? v place) (let ([p (named v place)]) (and p (equal? (part-name p) "g") (not (shape-in v place)))))
(define (things-ungrouped v place)
  (define p (named v place))
  (define own-look "This group has a look of its own, which the things in it would lose.")
  (cond
    [(not p) (values gone (list place))]
    [(not (thing-group? v place)) (values "This is not a group." (list place))]
    [else
     (define s (spot-of v place))
     (define kids (for/list ([_ (in-list (spot-kids s))] [i (in-naturals)]) (append place (list i))))
     (define drawn (filter (lambda (k) (named v k)) kids))
     (define transform (and (attr p 'transform) (string-trim (attr p 'transform))))
     (define looks (for/list ([a (in-list (spot-attrs s))] #:when (memq (string->symbol (first a)) handed-on)) (cons (first a) (spot-value s (first a)))))
     (define changes
       (append (list (list (spot-from s) (spot-open s) #"") (list (spot-close s) (spot-to s) #""))
               (append* (for/list ([k (in-list drawn)])
                          (define its (spot-of v k))
                          (append (if transform (value-change its "transform" (string-trim (string-append transform " " (or (spot-value its "transform") "")))) '())
                                  (append* (for/list ([l (in-list looks)] #:unless (raw its (car l))) (value-change its (car l) (cdr l)))))))))
     (define new (with-changes (things-bytes v) changes))
     (define after (read-things new))
     (define places (map (lambda (k) (append (holder place) (list (+ (last place) (last k))))) drawn))
     ;; everything that was in it looks as before
     (define same?
       (and after
            (for/and ([k (in-list drawn)] [q (in-list places)])
              (for/and ([its (in-list (things-parts v))] #:when (or (equal? (part-place its) k) (inside? (part-place its) k)))
                (define now (named after (append q (drop (part-place its) (length k)))))
                (and now (equal? (part-ops now) (part-ops its)))))
            (equal? (length (things-parts after)) (sub1 (length (things-parts v))))
            (not (for/or ([k '(opacity clip-path mask filter mix-blend-mode)]) (let ([its (style-ref (part-style p) k)]) (and its (not (member its '("1" "none" "normal")))))))))
     (if same? (values (settled new) places) (values own-look (list place)))]))

;; ---- lines between them -----------------------------------------------------------------------------

;; From each to the next, in the order they are given. form: 'arrow, 'elbow or 'line.
(define (things-connected v places form)
  (define its (filter (lambda (p) (let ([q (named v p)]) (and q (not (own-ends q)) (thing-box v p)))) (remove-duplicates places)))
  (cond
    [(< (length its) 2) (values "Choose the two shapes to connect." places)]
    [else
     (define back (root-back v))
     (define k (matrix-growth back))
     (define size (* k (drawing-least v)))
     (define write (number-writer v (/ 1 k)))
     (define name! (namer v))
     (define (middle p) (let ([c (box-middle (thing-box v p))]) (let-values ([(x y) (matrix-at back (car c) (cdr c))]) (cons x y))))
     (define-values (changes lines)
       (for/fold ([changes '()] [lines '()]) ([a (in-list its)] [b (in-list (cdr its))])
         (define-values (from by-from) (name! a))
         (define-values (to by-to) (name! b))
         (values (append by-from by-to changes)
                 (cons (tag v "path" (list (cons "data-rackmac" (if (eq? form 'elbow) "elbow" "arrow")) (cons "data-from" from) (cons "data-to" to)
                                           (cons "d" (line-words write (list (middle a) (middle b)) (and (not (eq? form 'line)) (* 0.03 size)))) (line-look (write (* 0.005 size)))))
                       lines))))
     (define count (length (spot-kids (things-root v))))
     (values (changed v (append changes (put-in-changes v (apply bytes-append (add-between (reverse lines) #"\n")))))
             (for/list ([_ (in-list lines)] [i (in-naturals)]) (list (+ count i))))]))

;; ---- the page ---------------------------------------------------------------------------------------

;; The drawing as large as what is in it, with some room round it.
(define (things-with-page-fitted v)
  (define boxes (filter values (map (lambda (p) (thing-box v p)) (things-places v))))
  (define back (root-back v))
  (cond
    [(null? boxes) "There is nothing in the drawing yet."]
    [else
     (match-define (list l t r b) (around boxes))
     (define room (* 0.03 (max (- r l) (- b t))))
     (page-changed v (list (- l room) (- t room) (+ r room) (+ b room)) back)]))
(define (page-changed v box back)
  (match-define (list l t r b) box)
  (match-define (list L T R B) (box-in back box))
  (define write (number-writer v (matrix-growth back)))
  (define root (things-root v))
  (with-changes (things-bytes v)
    (append (value-change root "viewBox" (string-join (map write (list L T (- R L) (- B T))) " ")) (value-change root "width" (write (- r l))) (value-change root "height" (write (- b t))))))

(define empty-drawing #"<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"960\" height=\"540\" viewBox=\"0 0 960 540\">\n</svg>\n")
