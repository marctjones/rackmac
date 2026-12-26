#lang racket/base
;; What each change of edit.rkt makes of one thing in a drawing, as pieces of the file for with-changes. Pure. For edit.rkt, whose contracts say what others may use, and
;; for arrange.rkt and paste.rkt, which change several at once.
(require racket/list racket/match racket/math racket/string (only-in "drawing.rkt" drawing-height drawing-width) "source.rkt" "steps.rkt" "style.rkt" "things.rkt" "tree.rkt" "values.rkt")
(provide (all-defined-out))

;; ---- another place, another size --------------------------------------------------------------------

(define no-move "This is placed by a style of the file, which Rackmac cannot change yet.")
;; A change that is given as pieces of the file, for with-changes, or as a string that says why there is none.
(define (changed v changes) (if (string? changes) changes (settled (with-changes (things-bytes v) changes))))
(define (all-changes lists) (or (findf string? lists) (append* lists)))

(define (things-with-box v place from to) (changed v (box-changes v place from to)))
(define (box-changes v place from to)
  (with-thing (v place p s)
    (match-define (list l t r b) from)
    (match-define (list L T R B) to)
    (define (times old new) (if (< old 1e-9) 1.0 (/ new old)))
    (define-values (kx ky) (values (times (- r l) (- R L)) (times (- b t) (- B T))))
    (define matrix (part-matrix p))
    (define back (matrix-inverse matrix))
    (define write (number-writer v (matrix-growth matrix)))
    (define moved? (and (< (abs (- kx 1)) 1e-9) (< (abs (- ky 1)) 1e-9)))
    (cond
      [(or (not back) (not (movable? p))) no-move]
      [moved?
       (define-values (x0 y0) (matrix-at back 0.0 0.0))
       (define-values (x1 y1) (matrix-at back (- L l) (- T t)))
       (moving s (- x1 x0) (- y1 y0) write)]
      ;; the words in a shape keep their size
      [(shape-in v place) => (lambda (shape) (box-changes v shape from to))]
      [(resized-attributes p s from to (number-writer v (matrix-growth (whole-matrix p))))]
      [(origin? p) no-move]
      [else
       (define change (matrix-times (shift L T) (matrix-times (scaling kx ky) (shift (- l) (- t)))))
       (define new (matrix-times back (matrix-times change (matrix-times matrix (part-own p)))))
       (value-change s "transform" (matrix-words write new))])))
;; A move in front of what the file says of its place; two in a row are one.
(define (moving s dx dy write)
  (define old (string-trim (or (spot-value s "transform") "")))
  (define new
    (match (regexp-match #px"^translate\\(\\s*([-+.0-9eE]+)(?:[\\s,]+([-+.0-9eE]+))?\\s*\\)(.*)$" old)
      [(list _ x y more) #:when (number-in x) (list (+ dx (number-in x)) (+ dy (or (and y (number-in y)) 0.0)) more)]
      [_ (list dx dy (if (string=? old "") "" (string-append " " old)))]))
  (define-values (x y) (values (write (first new)) (write (second new))))
  (define words (string-trim (string-append (if (and (string=? x "0") (string=? y "0")) "" (format "translate(~a ~a)" x y)) (third new))))
  (value-change s "transform" (if (string=? words "") #f words)))

;; The numbers of a simple shape, so that its line stays as wide and its corners as round; or #f where it needs a matrix. Its box has its line round it.
(define (resized-attributes p s from to write)
  (define m (whole-matrix p))
  (define back (and (< (+ (abs (vector-ref m 1)) (abs (vector-ref m 2))) 1e-9) (> (vector-ref m 0) 0) (> (vector-ref m 3) 0) (not (linked? p)) (matrix-inverse m)))
  (define (own b) (match-let ([(list l t r b) b]) (steps-box (moved-steps back (box-steps l t (- r l) (- b t))))))
  (define (numbers . keys) (let ([all (map (lambda (k) (plain-number p k)) keys)]) (and (andmap values all) all)))
  (define corners       ; of a polygon that has a width and a height
    (match (numbers-in (or (attr p 'points) ""))
      [(list xy ...) #:when (and (>= (length xy) 6) (even? (length xy)))
       (define all (let pairs ([l xy]) (if (null? l) '() (cons (cons (first l) (second l)) (pairs (cddr l))))))
       (and (> (- (apply max (map car all)) (apply min (map car all))) 0) (> (- (apply max (map cdr all)) (apply min (map cdr all))) 0) all)]
      [_ #f]))
  (define shape
    (and back
         (case (part-name p)
           [("rect") (match (numbers 'x 'y 'width 'height) [(list x y w h) #:when (and (> w 0) (> h 0)) (list x y (+ x w) (+ y h))] [_ #f])]
           [("ellipse") (match (numbers 'cx 'cy 'rx 'ry) [(list x y w h) #:when (and (> w 0) (> h 0)) (list (- x w) (- y h) (+ x w) (+ y h))] [_ #f])]
           [("circle") (match (numbers 'cx 'cy 'r) [(list x y r) #:when (> r 0) (list (- x r) (- y r) (+ x r) (+ y r))] [_ #f])]
           [("polygon") (and corners (map real->double-flonum (steps-box (map (lambda (c) (list 'line (car c) (cdr c))) corners))))]
           [else #f])))
  (and shape
       (let ()
         (match-define (list (list l t r b) (list L T R B)) (list (own from) (own to)))
         (match-define (list x y x2 y2) shape)
         (define-values (left top) (values (+ L (- x l)) (+ T (- y t))))
         (define-values (w h) (values (max (* 0.01 (- x2 x)) (- (- R (- r x2)) left)) (max (* 0.01 (- y2 y)) (- (- B (- b y2)) top))))
         (define (put . all) (append* (for/list ([a (in-list all)]) (value-change s (car a) (write (cdr a))))))
         (case (part-name p)
           [("rect") (put (cons "x" left) (cons "y" top) (cons "width" w) (cons "height" h))]
           [("polygon")
            (define (at c) (string-append (write (+ left (* w (/ (- (car c) x) (- x2 x))))) "," (write (+ top (* h (/ (- (cdr c) y) (- y2 y)))))))
            (value-change s "points" (string-join (map at corners) " "))]
           [("ellipse") (put (cons "cx" (+ left (/ w 2))) (cons "cy" (+ top (/ h 2))) (cons "rx" (/ w 2)) (cons "ry" (/ h 2)))]
           [else (and (< (abs (- w h)) (* 0.02 (max w h))) (put (cons "cx" (+ left (/ w 2))) (cons "cy" (+ top (/ h 2))) (cons "r" (/ (+ w h) 4))))]))))

(define (things-with-ends v place from to)
  (changed v (let ([now (thing-ends v place)]) (if now (line-changes v place now (list from to) '() (namer v)) no-move))))
;; from, to: its ends. along: the places of all that is moved with it. An end that is moved alone is attached to the shape it comes to; one that goes along with the shape
;; it is attached to stays so, and any other is let go.
(define (line-changes v place from to along name!)
  (with-thing (v place p s)
    (define moved (for/list ([a (in-list from)] [b (in-list to)]) (> (+ (abs (- (car a) (car b))) (abs (- (cdr a) (cdr b)))) 1e-6)))
    (define alone? (not (andmap values moved)))
    (define its-ends (ends-changes v place (first to) (second to)))
    (cond
      [(string? its-ends) its-ends]
      [else
       (append
        its-ends
        (append*
         (for/list ([moved? (in-list moved)] [at (in-list to)] [other (in-list (reverse to))] [key '("data-from" "data-to")] #:when moved?)
           (define held (let ([id (attr p (string->symbol key))]) (and id (place-of-id v id))))
           (define new (and alone? (thing-to-attach v place at other)))
           (cond [(and held (ormap (lambda (a) (or (equal? a held) (inside? held a))) along)) '()]
                 [new (define-values (id changes) (name! new)) (append changes (value-change s key id))]
                 [else (value-change s key #f)]))))])))
(define (ends-changes v place from to [points #f])
  (with-thing (v place p s)
    (define back (matrix-inverse (whole-matrix p)))
    (cond
      [(not (and back (thing-ends v place))) no-move]
      [else
       (define write (number-writer v (matrix-growth (whole-matrix p))))
       (define (own c) (let-values ([(x y) (matrix-at back (car c) (cdr c))]) (cons x y)))
       (define-values (a b) (values (own from) (own to)))
       (cond
         [(own-path p)
          => (lambda (its) (value-change s "d" (line-words write (map own (or points (if (equal? (attr p 'data-rackmac) "elbow") (cornered (point-box from) (point-box to)) (list from to)))) (cdr its))))]
         [else (append-map (lambda (k n) (value-change s k (write n))) '("x1" "y1" "x2" "y2") (list (car a) (cdr a) (car b) (cdr b)))])])))
;; An arrow is one path: along it, and then its head, so that every program shows it and it has one color. head: how long that is, or #f.
(define (line-words write points head)
  (define (at c) (string-append (write (car c)) " " (write (cdr c))))
  (define along (string-append "M" (at (first points)) (string-append* (map (lambda (c) (string-append "L" (at c))) (rest points)))))
  (match-define (list _ ... (cons x1 y1) (cons x2 y2)) points)
  (define way (if (and (= x1 x2) (= y1 y2)) 0.0 (atan (- y2 y1) (- x2 x1))))
  (define (back by) (at (cons (- x2 (* head (cos (+ way by)))) (- y2 (* head (sin (+ way by)))))))
  (if head (format "~aM~aL~aL~a" along (back 0.5) (at (cons x2 y2)) (back -0.5)) along))

;; ---- what lines are attached to ---------------------------------------------------------------------

(define (point-box c) (list (car c) (cdr c) (car c) (cdr c)))
(define (box-middle b) (match-let ([(list l t r b) b]) (cons (/ (+ l r) 2.0) (/ (+ t b) 2.0))))
(define (place-of-id v id) (for/first ([p (in-list (things-parts v))] #:when (equal? (attr p 'id) id)) (part-place p)))
;; The one that an end of the line would be attached to there: the smallest shape round the point that is not round the other end too, and does not fill most of the drawing.
(define (thing-to-attach v line at other)
  (define d (things-drawing v))
  (define most (* 0.6 (drawing-width d) (drawing-height d)))
  (define (round? b c) (match-let ([(list l t r b) b]) (and (<= l (car c) r) (<= t (cdr c) b))))
  (define (size b) (match-let ([(list l t r b) b]) (* (- r l) (- b t))))
  (define its
    (for*/list ([p (in-list (things-parts v))]
                #:unless (or (group? p) (own-ends p) (equal? (part-place p) line) (words-of-shape? v (part-place p)))
                [b (in-value (thing-box v (part-place p)))]
                #:when (and b (round? b at) (not (round? b other)) (< (size b) most)))
      (cons (size b) (part-place p))))
  (and (pair? its) (cdr (argmin car its))))
;; -> what gives the id of what is at a place, and the changes that give it one.
(define (namer v)
  (define last-one (for/fold ([n 0]) ([m (in-list (regexp-match* #px#"shape-([0-9]{1,9})" (things-bytes v) #:match-select second))]) (max n (string->number (bytes->string/latin-1 m)))))
  (define given (make-hash))
  (lambda (place)
    (define its (anchor-of v place))
    (define old (attr (named v its) 'id))
    (cond
      [old (values old '())]
      [(hash-ref given its #f) => (lambda (id) (values id '()))]
      [else
       (set! last-one (add1 last-one))
       (define id (format "shape-~a" last-one))
       (hash-set! given its id)
       (values id (value-change (spot-of v its) "id" id))])))

;; Where the line from the middle of a thing to a point leaves it. form: 'box, 'oval or 'diamond.
(define (edge-of box form to)
  (match-define (list l t r b) box)
  (match-define (cons x y) (box-middle box))
  (define-values (dx dy w h) (values (- (car to) x) (- (cdr to) y) (/ (- r l) 2.0) (/ (- b t) 2.0)))
  (define far       ; how many times as far as the edge it is
    (cond [(or (<= w 0) (<= h 0)) 0.0]
          [else (define-values (a c) (values (/ (abs dx) w) (/ (abs dy) h)))
                (case form [(oval) (sqrt (+ (* a a) (* c c)))] [(diamond) (+ a c)] [else (max a c)])]))
  (if (<= far 1) (cons x y) (cons (+ x (/ dx far)) (+ y (/ dy far)))))
(define (form-of p)
  (define turned? (match-let ([(vector a b c d _ _) (whole-matrix p)]) (> (+ (abs b) (abs c)) 1e-6)))
  (cond [turned? 'box]
        [(member (part-name p) '("circle" "ellipse")) 'oval]
        [(and (equal? (part-name p) "polygon") (= (length (numbers-in (or (attr p 'points) ""))) 8)) 'diamond]
        [else 'box]))
;; With corners, from the side of one box to that of another that faces it.
(define (cornered from to)
  (match-define (list (list l t r b) (list L T R B)) (list from to))
  (match-define (cons (cons x y) (cons X Y)) (cons (box-middle from) (box-middle to)))
  (define (gap a-from a-to b-from b-to) (max (- b-from a-to) (- a-from b-to)))
  (define-values (across down) (values (gap l r L R) (gap t b T B)))
  (define (even? a b) (< (abs (- a b)) 1e-3))
  (cond
    [(and (<= across 0) (<= down 0)) (list (cons x y) (cons X Y))]
    [(>= across down)
     (define-values (x1 x2) (if (< x X) (values r L) (values l R)))
     (define middle (/ (+ x1 x2) 2.0))
     (if (even? y Y) (list (cons x1 y) (cons x2 Y)) (list (cons x1 y) (cons middle y) (cons middle Y) (cons x2 Y)))]
    [else
     (define-values (y1 y2) (if (< y Y) (values b T) (values t B)))
     (define middle (/ (+ y1 y2) 2.0))
     (if (even? x X) (list (cons x y1) (cons X y2)) (list (cons x y1) (cons x middle) (cons X middle) (cons X y2)))]))

;; The file with what follows from its shapes: lines go to what they are attached to, and words stand in the middle of theirs.
(define (settled bs)
  (define v (and (regexp-match? #rx#"data-(rackmac|from|to)" bs) (read-things bs)))
  (cond
    [(not v) bs]
    [else
     (define ids (for/hash ([p (in-list (things-parts v))] #:when (attr p 'id)) (values (attr p 'id) p)))
     (define changes
       (for/list ([p (in-list (things-parts v))])
         (define place (part-place p))
         (cond [(shape-in v place) (label-changes v place)]
               [(or (attr p 'data-from) (attr p 'data-to)) (attached-changes v p ids)]
               [else '()])))
     (with-changes bs (append* (filter list? changes)))]))
(define (attached-changes v p ids)
  (define place (part-place p))
  (define ends (thing-ends v place))
  (define (held key) (let* ([id (attr p key)] [q (and id (hash-ref ids id #f))]) (and q (not (equal? (part-place q) place)) (thing-box v (part-place q)) q)))
  (define-values (from to) (values (held 'data-from) (held 'data-to)))
  (define (box-at q end) (if q (thing-box v (part-place q)) (point-box end)))
  (define (gone key q) (if (and (attr p key) (not q)) (value-change (spot-of v place) (symbol->string key) #f) '()))
  (cond
    [(not ends) '()]
    [else
     (define-values (a b) (values (box-at from (first ends)) (box-at to (second ends))))
     (define points
       (if (equal? (attr p 'data-rackmac) "elbow")
           (cornered a b)
           (list (if from (edge-of a (form-of from) (box-middle b)) (first ends)) (if to (edge-of b (form-of to) (box-middle a)) (second ends)))))
     (define new (if (or from to) (ends-changes v place (first points) (last points) points) '()))
     (append (if (string? new) '() new) (gone 'data-from from) (gone 'data-to to))]))

;; ---- words in a shape -------------------------------------------------------------------------------

;; How wide a letter is, about: nothing here knows the fonts.
(define letter-width 0.56)
(define (lines-in words most)
  (for/fold ([lines '()] #:result (reverse lines)) ([w (in-list (string-split words))])
    (if (and (pair? lines) (<= (+ (string-length (car lines)) 1 (string-length w)) most)) (cons (string-append (car lines) " " w) (cdr lines)) (cons w lines))))
;; box: of the shape, in the units that its words are in.
(define (label-bytes v words box form size write)
  (define wide (* (- (third box) (first box)) (case form [(oval) 0.7] [(diamond) 0.6] [else 0.9])))
  (define lines (lines-in words (max 1 (exact-floor (/ wide (* letter-width size))))))
  (match-define (cons x y) (box-middle box))
  (define tag (string->bytes/latin-1 (string-append (prefix-of v) "tspan")))
  (apply bytes-append
         (for/list ([line (in-list lines)] [i (in-naturals)])
           (define at (+ y (* size (+ 0.35 (* 1.2 (- i (/ (sub1 (length lines)) 2.0)))))))
           (bytes-append #"<" tag #" x=\"" (written (write x)) #"\" y=\"" (written (write at)) #"\">" (written line) #"</" tag #">"))))
(define (box-in matrix box)      ; as another's units have it
  (define-values (l t r b) (apply values box))
  (steps-box (moved-steps matrix (box-steps l t (- r l) (- b t)))))
(define (label-changes v place [words (words-in-shape v place)])
  (define text (named v (text-in place)))
  (define s (spot-of v (text-in place)))
  (define shape (named v (shape-in v place)))
  (define back (matrix-inverse (whole-matrix text)))
  (define box (thing-box v place))
  (cond
    [(and back box (< (spot-open s) (spot-to s)))
     (define new (label-bytes v words (box-in back box) (form-of shape) (style-size (part-style text)) (number-writer v (matrix-growth (whole-matrix text)))))
     (if (equal? new (subbytes (things-bytes v) (spot-open s) (spot-close s))) '() (list (list (spot-open s) (spot-close s) new)))]
    [else '()]))
;; A shape gets words: it and they are a group then.
(define (labelled-changes v place words)
  (define p (named v place))
  (define s (spot-of v place))
  (define back (matrix-inverse (part-matrix p)))
  (define box (box-in back (thing-box v place)))
  (define write (number-writer v (matrix-growth (part-matrix p))))
  (define size (min (usual-size v) (* 0.5 (matrix-growth (part-matrix p)) (- (fourth box) (second box)))))
  (define own-size (/ size (matrix-growth (part-matrix p))))
  (define-values (g text) (values (string->bytes/latin-1 (string-append (prefix-of v) "g")) (string->bytes/latin-1 (string-append (prefix-of v) "text"))))
  (define look (format "fill:~a;stroke:none;text-anchor:middle;font-family:sans-serif;font-size:~apx" usual-words (write own-size)))
  (list (list (spot-from s) (spot-from s) (bytes-append #"<" g #" data-rackmac=\"shape\">"))
        (list (spot-to s) (spot-to s)
              (bytes-append #"<" text #" style=\"" (string->bytes/latin-1 look) #"\">" (label-bytes v words box (form-of p) own-size write) #"</" text #"></" g #">"))))

;; ---- colors and words -------------------------------------------------------------------------------

(define (things-with-color v place which color) (changed v (paint-changes v place which color)))
(define (paint-changes v place which color)
  (with-thing (v place p s)
    (define to (if (symbol? color) "none" color))
    (define its (painted-parts v place which))
    (cond
      [(null? its) (if (eq? which 'fill) "There is nothing in this that has a fill color." "There is nothing in this that has a line color.")]
      [(ormap (lambda (q) (member (part-name q) '("image" "foreignObject" "switch"))) its) "A picture has no color to change."]
      [else
         (append* (for/list ([q (in-list its)])
                    (define spot (spot-of v (part-place q)))
                    (append (color-changes spot which to (hash-ref (part-ruled q) which #f))
                            ;; the words in it that have one of their own
                            (if (equal? (part-name q) "text") (let in ([s spot]) (append* (for/list ([k (in-list (spot-kids s))]) (append (if (says-itself? k which) (color-changes k which to #f) '()) (in k))))) '()))))])))
(define (things-with-size v place which size)
  (with-thing (v place p s)
    (define its (sized-parts v place which))
    (cond
      [(null? its) (if (eq? which 'font-size) "There are no words in this." "There is no line in this. Give it a line color first.")]
      [else
       (changed v (append* (for/list ([q (in-list its)])
                             (define growth (matrix-growth (whole-matrix q)))
                             (define to ((number-writer v growth) (/ size growth)))
                             (define spot (spot-of v (part-place q)))
                             ;; a font that is said in one piece in its style is stronger than an attribute
                             (define ruled? (or (hash-ref (part-ruled q) which #f) (and (eq? which 'font-size) (regexp-match? #px"(?i:(^|;)\\s*font\\s*:)" (or (raw spot "style") "")))))
                             (append (color-changes spot which to ruled?)
                                     (if (eq? which 'font-size)
                                         (let in ([s spot]) (append* (for/list ([k (in-list (spot-kids s))]) (append (if (says-itself? k which) (color-changes k which to #f) '()) (in k)))))
                                         '())))))])))
(define (says-rx which) (byte-pregexp (string->bytes/latin-1 (format "(?i:(^|;)(\\s*)~a\\s*:[^;]*)" which))))
(define (says-itself? s which) (or (raw s (symbol->string which)) (regexp-match? (says-rx which) (regexp-replace* #rx"/[*].*?[*]/" (or (raw s "style") "") ""))))
;; Where the file says it, or where it is stronger than the file's rules.
(define (color-changes s which to ruled?)
  (define name (symbol->string which))
  ;; without the remarks in it, which may stand before a name
  (define style (let ([its (raw s "style")]) (and its (regexp-replace* #rx"/[*].*?[*]/" its ""))))
  (define said (string-append name ":" to (if (eq? ruled? 'must) " !important" "")))
  (define (in-style new) (list (raw-change s "style" (bytes->string/latin-1 new))))
  (cond
    [(and style (regexp-match? (says-rx which) style)) (in-style (regexp-replace* (says-rx which) (string->bytes/latin-1 style) (string->bytes/latin-1 (string-append "\\1\\2" said))))]
    [(not ruled?) (value-change s name to)]
    [style (in-style (string->bytes/latin-1 (string-append (string-trim style #px"[\\s;]+" #:left? #f) (if (regexp-match? #px"\\S" style) ";" "") said)))]
    [else (value-change s "style" said)]))

(define (things-with-words v place words)
  (with-thing (v place p s)
    (cond
      [(and (shape-in v place) (regexp-match? #px"\\S" words)) (changed v (label-changes v place (string-normalize-spaces words)))]
      [(and (thing-holds-words? v place) (regexp-match? #px"\\S" words)) (changed v (labelled-changes v place (string-normalize-spaces words)))]
      [(and (not (thing-words v place)) (not (thing-holds-words? v place))) "These words are in several pieces, which Rackmac cannot change yet."]
      [(not (regexp-match? #px"\\S" words)) "Type some words, or delete the text."]
      [else
       (define range (first (word-ranges v s)))
       ;; a length that the old words were made to fit would squeeze the new ones
       (define fitted (let look ([s s]) (append (value-change s "textLength" #f) (append-map look (spot-kids s)))))
       (changed v (cons (list (car range) (cdr range) (written words)) fitted))])))

;; ---- taking out and putting in ----------------------------------------------------------------------

(define (things-without v place) (changed v (delete-changes v place)))
;; What takes an element out, with its line where it has one of its own.
(define (whole-line v s)
  (define bs (things-bytes v))
  (define from
    (let back ([i (spot-from s)])
      (cond [(= i 0) (spot-from s)] [(memv (bytes-ref bs (sub1 i)) '(9 13 32)) (back (sub1 i))] [(= (bytes-ref bs (sub1 i)) 10) (sub1 i)] [else (spot-from s)])))
  (list from (spot-to s) #""))
(define (delete-changes v place)
  (with-thing (v place p s)
    (define bs (things-bytes v))
    (define names (let look ([s s]) (append (let ([id (raw s "id")]) (if id (list id) '())) (append-map look (spot-kids s)))))
    (define (used? id) (let ([rx (byte-regexp (bytes-append #"#" (regexp-quote (string->bytes/latin-1 id)) #"[\"')&]"))]) (or (regexp-match? rx bs 0 (spot-from s)) (regexp-match? rx bs (spot-to s)))))
    (cond
      ;; other things are made of it: it stays in the file and does not show here
      [(ormap used? names)
       (define tag (string->bytes/latin-1 (string-append (prefix-of v) "defs")))
       (list (list (spot-from s) (spot-from s) (bytes-append #"<" tag #">")) (list (spot-to s) (spot-to s) (bytes-append #"</" tag #">")))]
      [else (list (whole-line v s))])))

(define-values (usual-fill usual-line usual-words) (values "#dbe9f9" "#2f6fb5" "#202124"))
(define (drawing-least v) (let ([d (things-drawing v)]) (min (drawing-width d) (drawing-height d))))
(define (usual-size v) (* 0.045 (drawing-least v)))        ; of words, in the drawing's units
(define (tag v name attrs [inside #f])
  (define its (string->bytes/latin-1 (string-append (prefix-of v) name)))
  (bytes-append #"<" its (apply bytes-append (for/list ([a (in-list attrs)]) (bytes-append #" " (string->bytes/latin-1 (car a)) #"=\"" (written (cdr a)) #"\"")))
                (if inside (bytes-append #">" (written inside) #"</" its #">") #"/>")))
(define (line-look width) (cons "style" (format "fill:none;stroke:~a;stroke-width:~a;stroke-linecap:round;stroke-linejoin:round" usual-line width)))
;; What is put in is in the root's units. back: from the drawing's to those.
(define (root-back v) (or (matrix-inverse (things-units v)) unmoved))

(define (things-with-added v form)
  (define back (root-back v))
  (define k (matrix-growth back))
  (define least (drawing-least v))
  (define size (* k least))
  (define write (number-writer v (/ 1 k)))
  (define-values (cx cy)
    (let-values ([(x y) (free-place v (/ (drawing-width (things-drawing v)) 2) (/ (drawing-height (things-drawing v)) 2))]) (matrix-at back x y)))
  (define-values (w h) (values (* 0.3 size) (* 0.18 size)))
  (define-values (x y) (values (- cx (/ w 2)) (- cy (/ h 2))))
  (define line (write (* 0.005 size)))
  (define filled (cons "style" (format "fill:~a;stroke:~a;stroke-width:~a" usual-fill usual-line line)))
  (define lined (line-look line))
  (define box (list (cons "x" (write x)) (cons "y" (write y)) (cons "width" (write w)) (cons "height" (write h))))
  (define new
    (match form
      ['rectangle (tag v "rect" (append box (list filled)))]
      ['rounded (tag v "rect" (append box (list (cons "rx" (write (* 0.2 h))) filled)))]
      ['oval (tag v "ellipse" (list (cons "cx" (write cx)) (cons "cy" (write cy)) (cons "rx" (write (/ w 2))) (cons "ry" (write (/ h 2))) filled))]
      ['diamond (tag v "polygon" (list (cons "points" (string-join (for/list ([c (list (cons cx y) (cons (+ x w) cy) (cons cx (+ y h)) (cons x cy))]) (string-append (write (car c)) "," (write (cdr c)))) " ")) filled))]
      ['line (tag v "line" (list (cons "x1" (write x)) (cons "y1" (write cy)) (cons "x2" (write (+ x w))) (cons "y2" (write cy)) lined))]
      ['arrow (tag v "path" (list (cons "data-rackmac" "arrow") (cons "d" (line-words write (list (cons x cy) (cons (+ x w) cy)) (* 0.03 size))) lined))]
      [(cons 'words (? string? words))
       (tag v "text" (list (cons "x" (write cx)) (cons "y" (write cy)) (cons "text-anchor" "middle") (cons "style" (format "fill:~a;stroke:none;font-family:sans-serif;font-size:~apx" usual-words (write (* k (usual-size v))))))
            words)]))
  (values (changed v (put-in-changes v new)) (list (length (spot-kids (things-root v))))))
;; Beside what stands there already, as a pile of cards.
(define (free-place v x y)
  (define step (* 0.05 (drawing-least v)))
  (define taken (filter values (map (lambda (p) (let ([b (thing-box v p)]) (and b (box-middle b)))) (things-places v))))
  (let look ([x x] [y y] [more 12])
    (if (and (> more 0) (for/or ([c (in-list taken)]) (< (max (abs (- (car c) x)) (abs (- (cdr c) y))) (* 0.6 step)))) (look (+ x step) (+ y step) (sub1 more)) (values x y))))
;; On top of all others, and on a line of its own where the file has lines.
(define (put-in-changes v new)
  (define-values (bs root) (values (things-bytes v) (things-root v)))
  (cond
    [(= (spot-close root) (spot-to root))       ; <svg/>
     (define slash (let find ([i (sub1 (spot-open root))]) (if (= (bytes-ref bs i) 47) i (find (sub1 i)))))
     (list (list slash (spot-to root) (bytes-append #">" new #"</" (string->bytes/latin-1 (spot-name root)) #">")))]
    [else
     (define after (let find ([i (spot-close root)]) (if (and (> i 0) (memv (bytes-ref bs (sub1 i)) '(9 10 13 32))) (find (sub1 i)) i)))
     (define gap (cond [(regexp-match #px#"\n([ \t]*)<[^\n]*$" bs 0 after)
                        => (lambda (m) (bytes-append #"\n" (if (= after (spot-open root)) #"  " (second m))))]
                       [(= after (spot-open root)) (if (< after (spot-close root)) #"\n  " #"")]
                       [else #""]))
     (list (list after after (bytes-append gap new)))]))

;; ---- Undo -------------------------------------------------------------------------------------------

(define (bytes-difference old new)
  (define-values (m n) (values (bytes-length old) (bytes-length new)))
  (define most (min m n))
  (define from (let loop ([i 0]) (if (and (< i most) (eq? (bytes-ref old i) (bytes-ref new i))) (loop (add1 i)) i)))
  (define same (let loop ([i 0]) (if (and (< i (- most from)) (eq? (bytes-ref old (- m i 1)) (bytes-ref new (- n i 1)))) (loop (add1 i)) i)))
  (list from (subbytes old from (- m same)) (subbytes new from (- n same))))
(define (bytes-with-difference bs change)
  (match-define (list from gone come) change)
  (define to (+ from (bytes-length gone)))
  (unless (and (<= to (bytes-length bs)) (equal? (subbytes bs from to) gone)) (raise-arguments-error 'bytes-with-difference "the file is another one"))
  (values (bytes->immutable-bytes (bytes-append (subbytes bs 0 from) come (subbytes bs to))) (list from come gone)))
