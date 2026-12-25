#lang racket/base
;; Changes to a drawing in an SVG file (docs/SVG.md, "Changing one"). Pure. What is drawn is read as for showing it, and a change is made in the file's own bytes, only
;; where the thing stands that it is about; so whatever else is in the file stays as it was written, also what Rackmac does not know.
;;
;; A thing is named by its place: the numbers of the elements that lead to it from the root, from 0. A change keeps the places of the others, but for one taken out.
(require racket/contract/base racket/list racket/match racket/math racket/string "bounds.rkt" "drawing.rkt" "outline.rkt" "reader.rkt" "source.rkt" "steps.rkt" "style.rkt" "tree.rkt" "values.rkt")
(define place/c (listof exact-nonnegative-integer?))
(define box/c (list/c real? real? real? real?))       ; left, top, right and bottom
(define point/c (cons/c real? real?))
(define result/c (or/c string? bytes?))        ; the file with the change, or why there is none
(provide
 place/c
 (contract-out
  [things? (-> any/c boolean?)]
  [read-things (-> bytes? (or/c #f things?))]                                 ; #f for a file whose things cannot be changed. exn:fail:user as read-svg
  [things-places (-> things? (listof place/c))]                               ; of those that a person takes for one thing, from the back to the front
  ;; The one at a point of the drawing. within: what is chosen already; a click on that goes to the thing in it. reach: how near is near enough.
  [thing-at (->* (things? real? real?) (#:within (or/c #f place/c) #:reach (>=/c 0)) (or/c #f place/c))]
  [thing-box (-> things? place/c (or/c #f bounds/c))]
  [thing-ends (-> things? place/c (or/c #f (list/c point/c point/c)))]        ; of a line or an arrow, which has no box to take hold of
  [same-things? (-> things? things? boolean?)]                                ; whether each place is still that of the same thing, however it looks now
  [thing-kind (-> things? place/c (or/c #f string?))]                         ; its element's name, or "arrow"
  [thing-form? (-> things? place/c boolean?)]                                 ; whether it keeps its form when it is made larger
  [thing-movable? (-> things? place/c boolean?)]
  [thing-words (-> things? place/c (or/c #f string?))]                        ; those that can be changed: of a text in one piece
  [thing-color (-> things? place/c (or/c 'fill 'stroke) (or/c #f string?))]   ; as the file has it
  [things-with-box (-> things? place/c box/c box/c result/c)]           ; from one box to another
  [things-with-ends (-> things? place/c point/c point/c result/c)]
  [things-with-color (-> things? place/c (or/c 'fill 'stroke) (or/c 'none string?) result/c)]     ; a color as #rrggbb
  [things-with-words (-> things? place/c string? result/c)]
  [things-without (-> things? place/c result/c)]
  ;; form: 'rectangle, 'rounded, 'oval, 'line, 'arrow, or (cons 'words string). It is on top of the others, in the middle; where: its place then.
  [things-with-added (-> things? any/c (values result/c place/c))]
  ;; For Undo: what leads from one file to another, and that done, with what leads back.
  [bytes-difference (-> bytes? bytes? list?)]
  [bytes-with-difference (-> bytes? list? (values bytes? list?))]))

(struct things (bytes drawing parts root by-place outer))

(define (read-things bytes)
  (define root (find-spots bytes))
  (cond
    [(not root) #f]
    [else
     (define-values (d parts tree) (read-svg-parts bytes))
     ;; what is in one of several ways of saying a thing is no thing of its own
     (define its (let ([switches (filter (lambda (p) (equal? (part-name p) "switch")) parts)]) (filter (lambda (p) (not (ormap (lambda (s) (inside? (part-place p) (part-place s))) switches))) parts)))
     (and (same-shape? tree root)
          (things bytes d its root (for/hash ([p (in-list its)]) (values (part-place p) p)) (outer-places its)))]))
;; Whether both ways of reading the file found the same elements, so that a place is the same one in both.
(define (same-shape? n s)
  (define its (node-elements n))
  (and (= (length its) (length (spot-kids s))) (andmap same-shape? its (spot-kids s))))

(define (named v place) (hash-ref (things-by-place v) place #f))
(define (spot-of v place) (spot-at (things-root v) place))
(define-syntax-rule (with-thing (v place p s) body ...)
  (let ([p (named v place)] [s (spot-of v place)]) (if (and p s) (let () body ...) "That is not in the drawing any more.")))

;; ---- which thing ------------------------------------------------------------------------------------

(define (group? p) (member (part-name p) '("g" "a" "svg")))
(define (inside? place of) (and (> (length place) (length of)) (equal? (take place (length of)) of)))
(define (before? a b)
  (cond [(null? a) (pair? b)] [(null? b) #f] [(= (car a) (car b)) (before? (cdr a) (cdr b))] [else (< (car a) (car b))]))
(define (layer? p) (for/or ([(name v) (in-hash (node-attrs (part-node p)))]) (and (equal? v "layer") (regexp-match? #rx":groupmode$" (symbol->string name)))))       ; as Inkscape has them
;; A layer, or a group that holds all there is, is no thing to a person; what is in it is.
(define (outer-places parts)
  (define places (for/hash ([p (in-list parts)]) (values (part-place p) p)))
  (define kids      ; the place of what holds them -> those right in it, in the file's order
    (for/fold ([kids (hash)]) ([p (in-list (reverse parts))] #:unless (null? (part-place p)))
      (define holder (let up ([at (drop-right (part-place p) 1)]) (if (or (null? at) (hash-ref places at #f)) at (up (drop-right at 1)))))
      (hash-update kids holder (lambda (l) (cons p l)) '())))
  (let open ([place '()])
    (define its (hash-ref kids place '()))
    (append* (for/list ([p (in-list its)])
               (if (and (group? p) (hash-ref kids (part-place p) #f) (or (null? (cdr its)) (layer? p) (equal? (part-name p) "svg"))) (open (part-place p)) (list (part-place p)))))))
(define (things-places v) (things-outer v))
(define (same-things? a b)
  (define-values (its others) (values (things-by-place a) (things-by-place b)))
  (and (= (hash-count its) (hash-count others))
       (for/and ([(place p) (in-hash its)]) (let ([q (hash-ref others place #f)]) (and q (equal? (part-name p) (part-name q)))))))

(define (thing-at v x y #:within [within #f] #:reach [reach 0])
  (define leaves (sort (filter (lambda (p) (not (group? p))) (things-parts v)) (lambda (a b) (before? b a)) #:key part-place))
  ;; the one on top; what is only a line is hit from near by too
  (define (lines? p) (member (style-ref (part-style p) 'fill "none") '("none" "transparent")))
  (define (hit near) (for/first ([p (in-list leaves)] #:when (near? (part-ops p) x y (near p))) (part-place p)))
  (define leaf (or (hit (lambda (p) (if (or (equal? (part-name p) "line") (lines? p)) reach 0))) (and (> reach 0) (hit (lambda (_) reach)))))
  (define outer (and leaf (findf (lambda (o) (or (equal? o leaf) (inside? leaf o))) (things-outer v))))
  (define (next-in from)         ; on the way from what holds the leaf to it
    (for*/first ([n (in-range (add1 (length from)) (add1 (length leaf)))] [place (in-value (take leaf n))] #:when (named v place)) place))
  (cond
    [(or (not outer) (not within) (equal? within leaf)) (or (and outer within leaf) outer)]
    [(inside? leaf within) (next-in within)]
    ;; beside what is chosen in a group: the one beside it
    [(and (inside? within outer) (inside? leaf (drop-right within 1))) (next-in (drop-right within 1))]
    [else outer]))

(define (near? ops x y reach)
  (define (in-box? b) (and b (<= (- (first b) reach) x (+ (third b) reach)) (<= (- (second b) reach) y (+ (fourth b) reach))))
  (for/or ([o (in-list ops)])
    (match o
      [(fill _ steps) (and (in-box? (steps-box steps)) (in-outline? steps x y reach))]
      [(or (? words?) (? photo?)) (in-box? (ops-box (list o) #:guess? #t))]
      [(group _ clip cover _ ops) (and (or (not clip) (in-box? clip)) (or (not cover) (in-box? (ops-box cover #:guess? #t))) (near? ops x y reach))]
      [(mixed _ ops) (near? ops x y reach)]
      [(filtered _ _ _ ops _) (near? ops x y reach)])))
(define (in-outline? steps x y reach)
  (define box (steps-box steps))
  (define parts (flat-parts steps (max 1e-6 (/ (max (- (third box) (first box)) (- (fourth box) (second box))) 500))))
  (define-values (turns near)
    (for*/fold ([turns 0] [near +inf.0]) ([part (in-list parts)] #:when (pair? (cdr part))
                                          [side (in-list (map cons (cdr part) (append (cddr part) (list (cadr part)))))])
      (match-define (cons a b) side)
      (define-values (ax ay bx by) (values (car a) (cdr a) (car b) (cdr b)))
      (define turn (- (* (- bx ax) (- y ay)) (* (- x ax) (- by ay))))
      (define long (+ (sqr (- bx ax)) (sqr (- by ay))))
      (define t (if (> long 0) (max 0 (min 1 (/ (+ (* (- x ax) (- bx ax)) (* (- y ay) (- by ay))) long))) 0))
      (values (cond [(and (<= ay y) (> by y) (> turn 0)) (add1 turns)] [(and (> ay y) (<= by y) (< turn 0)) (sub1 turns)] [else turns])
              (if (> reach 0) (min near (sqrt (+ (sqr (- x (+ ax (* t (- bx ax))))) (sqr (- y (+ ay (* t (- by ay)))))))) near))))
  (or (not (zero? turns)) (<= near reach)))

;; ---- what it is -------------------------------------------------------------------------------------

(define (thing-box v place) (let ([p (named v place)]) (and p (ops-box (part-ops p) #:guess? #t))))
(define (thing-kind v place) (let ([p (named v place)]) (and p (if (own-arrow? p) "arrow" (part-name p)))))
(define (thing-form? v place) (let ([p (named v place)]) (and p (member (part-name p) '("circle" "text" "image" "use" "switch" "foreignObject")) #t)))
(define (thing-movable? v place) (let ([p (named v place)]) (and p (movable? p))))
;; Its place can be said in its attributes, and is not said by a style, which would be stronger.
(define (movable? p) (not (or (hash-ref (part-ruled p) 'transform #f) (regexp-match? #px"(?i:(^|;)\\s*transform\\s*:)" (or (attr p 'style) "")))))
(define (origin? p) (and (style-ref (part-style p) 'transform-origin) #t))
;; Whether something of it is made from its units, and would not go along with its numbers.
(define (linked? p) (for/or ([k '(fill stroke clip-path mask filter marker-start marker-mid marker-end)]) (regexp-match? #rx"url" (or (style-ref (part-style p) k) ""))))
(define (attr p name) (node-attr (part-node p) name))
(define (whole-matrix p) (matrix-times (part-matrix p) (part-own p)))

(define arrow-rx #px"^M([-0-9.e]+) ([-0-9.e]+)L([-0-9.e]+) ([-0-9.e]+)M")
(define (own-arrow? p) (and (equal? (part-name p) "path") (equal? (attr p 'data-rackmac) "arrow") (regexp-match? arrow-rx (or (attr p 'd) ""))))
(define (plain-number p name) (let ([s (attr p name)]) (cond [(not s) 0.0] [(regexp-match? #px"^\\s*[-+.0-9eE]+\\s*(px)?\\s*$" s) (length-in s)] [else #f])))
(define (own-ends p)       ; in its own units
  (cond
    [(equal? (part-name p) "line") (let ([all (for/list ([k '(x1 y1 x2 y2)]) (plain-number p k))]) (and (andmap values all) all))]
    [(own-arrow? p) (map number-in (cdr (regexp-match arrow-rx (attr p 'd))))]
    [else #f]))
(define (thing-ends v place)
  (define p (named v place))
  (define its (and p (movable? p) (own-ends p)))
  (and its (matrix-inverse (whole-matrix p))
       (match-let ([(list x1 y1 x2 y2) its])
         (define (at x y) (let-values ([(x y) (matrix-at (whole-matrix p) x y)]) (cons x y)))
         (list (at x1 y1) (at x2 y2)))))

(define (thing-words v place)
  (define p (named v place))
  (define s (and p (equal? (part-name p) "text") (spot-of v place)))
  (define spread? (let look ([n (and p (part-node p))]) (and n (or (for/or ([k '(x y dx dy rotate)]) (regexp-match? #px"\\S[\\s,]+\\S" (node-attr n k ""))) (ormap look (node-elements n))))))
  (and s (not spread?) (= (length (word-ranges v s)) 1) (string-normalize-spaces (node-text (part-node p)))))
;; Where words that show stand in the file, in it or in what is in it.
(define (word-ranges v s)
  (define bs (things-bytes v))
  (append (filter (lambda (r) (regexp-match? #px#"\\S" bs (car r) (cdr r))) (spot-texts s))
          (append-map (lambda (k) (word-ranges v k)) (spot-kids s))))

(define (thing-color v place which)
  (for/or ([p (in-list (painted-parts v place which))])
    (define c (style-color (part-style p) which))
    (and c (string-append "#" (substring (color-text (list (first c) (second c) (third c) 1)) 3)))))

;; ---- numbers in the file ----------------------------------------------------------------------------

;; As many places as show, for a unit that is so large in the drawing.
(define ((number-writer v grow) n)
  (define d (things-drawing v))
  (define fine (/ (max (drawing-width d) (drawing-height d)) 1e5 (max grow 1e-12)))
  (define places (max 0 (min 9 (exact-ceiling (- (/ (log fine) (log 10)))))))
  (define text (if (= places 0) (number->string (exact-round n)) (real->decimal-string (inexact->exact n) places)))
  (define short (if (regexp-match? #rx"[.]" text) (regexp-replace #rx"[.]?0*$" text "") text))
  (if (string=? short "-0") "0" short))
(define (matrix-words write m) (match-let ([(vector a b c d e f) m]) (define (part n) (let ([s (regexp-replace #rx"[.]?0*$" (real->decimal-string (inexact->exact n) 6) "")]) (if (member s '("-0" "")) "0" s))) (format "matrix(~a ~a ~a ~a ~a ~a)" (part a) (part b) (part c) (part d) (write e) (write f))))

;; ---- another place, another size --------------------------------------------------------------------

(define no-move "This is placed by a style of the file, which Rackmac cannot change yet.")
(define (things-with-box v place from to)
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
       (with-changes (things-bytes v) (moving s (- x1 x0) (- y1 y0) write))]
      [(resized-attributes p s from to (number-writer v (matrix-growth (whole-matrix p)))) => (lambda (changes) (with-changes (things-bytes v) changes))]
      [(origin? p) no-move]
      [else
       (define change (matrix-times (shift L T) (matrix-times (scaling kx ky) (shift (- l) (- t)))))
       (define new (matrix-times back (matrix-times change (matrix-times matrix (part-own p)))))
       (with-changes (things-bytes v) (value-change s "transform" (matrix-words write new)))])))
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
  (define shape
    (and back
         (case (part-name p)
           [("rect") (match (numbers 'x 'y 'width 'height) [(list x y w h) #:when (and (> w 0) (> h 0)) (list x y (+ x w) (+ y h))] [_ #f])]
           [("ellipse") (match (numbers 'cx 'cy 'rx 'ry) [(list x y w h) #:when (and (> w 0) (> h 0)) (list (- x w) (- y h) (+ x w) (+ y h))] [_ #f])]
           [("circle") (match (numbers 'cx 'cy 'r) [(list x y r) #:when (> r 0) (list (- x r) (- y r) (+ x r) (+ y r))] [_ #f])]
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
           [("ellipse") (put (cons "cx" (+ left (/ w 2))) (cons "cy" (+ top (/ h 2))) (cons "rx" (/ w 2)) (cons "ry" (/ h 2)))]
           [else (and (< (abs (- w h)) (* 0.02 (max w h))) (put (cons "cx" (+ left (/ w 2))) (cons "cy" (+ top (/ h 2))) (cons "r" (/ (+ w h) 4))))]))))

(define (things-with-ends v place from to)
  (with-thing (v place p s)
    (define back (matrix-inverse (whole-matrix p)))
    (cond
      [(not (and back (thing-ends v place))) no-move]
      [else
       (define write (number-writer v (matrix-growth (whole-matrix p))))
       (define-values (x1 y1) (matrix-at back (car from) (cdr from)))
       (define-values (x2 y2) (matrix-at back (car to) (cdr to)))
       (with-changes (things-bytes v)
         (if (own-arrow? p)
             (value-change s "d" (arrow-words write x1 y1 x2 y2 (head-of (attr p 'd))))
             (append-map (lambda (k n) (value-change s k (write n))) '("x1" "y1" "x2" "y2") (list x1 y1 x2 y2))))])))
;; An arrow is one line: along it, and then its head, so that every program shows it and it has one color. head: how long that is.
(define (arrow-words write x1 y1 x2 y2 head)
  (define way (if (and (= x1 x2) (= y1 y2)) 0.0 (atan (- y2 y1) (- x2 x1))))
  (define (back by) (format "~a ~a" (write (- x2 (* head (cos (+ way by))))) (write (- y2 (* head (sin (+ way by)))))))
  (format "M~a ~aL~a ~aM~aL~a ~aL~a" (write x1) (write y1) (write x2) (write y2) (back 0.5) (write x2) (write y2) (back -0.5)))
(define (head-of d)
  (match (path-in d)
    [(list _ (list 'line x y) (list 'move hx hy) _ ...) (sqrt (+ (sqr (- x hx)) (sqr (- y hy))))]
    [_ 10.0]))

;; ---- colors and words -------------------------------------------------------------------------------

;; The parts that a color is for: the one itself, or of a group those in it that have such a color.
(define (painted-parts v place which)
  (define p (named v place))
  (cond
    [(not p) '()]
    [(not (or (group? p) (equal? (part-name p) "switch"))) (list p)]
    [else (filter (lambda (q) (and (inside? (part-place q) place) (not (group? q)) (member (part-name q) '("path" "rect" "circle" "ellipse" "line" "polyline" "polygon" "text" "use"))
                                   (let ([its (style-ref (part-style q) which)]) (and its (not (string-ci=? its "none"))))))
                  (things-parts v))]))
(define (things-with-color v place which color)
  (with-thing (v place p s)
    (define to (if (symbol? color) "none" color))
    (define its (painted-parts v place which))
    (cond
      [(null? its) (if (eq? which 'fill) "There is nothing in this that has a fill color." "There is nothing in this that has a line color.")]
      [(ormap (lambda (q) (member (part-name q) '("image" "foreignObject" "switch"))) its) "A picture has no color to change."]
      [else
       (with-changes (things-bytes v)
         (append* (for/list ([q (in-list its)])
                    (define spot (spot-of v (part-place q)))
                    (append (color-changes spot which to (hash-ref (part-ruled q) which #f))
                            ;; the words in it that have one of their own
                            (if (equal? (part-name q) "text") (let in ([s spot]) (append* (for/list ([k (in-list (spot-kids s))]) (append (if (says-itself? k which) (color-changes k which to #f) '()) (in k))))) '())))))])))
(define (says-rx which) (byte-pregexp (string->bytes/latin-1 (format "(?i:(^|;)(\\s*)~a\\s*:[^;]*)" which))))
(define (raw s name) (let ([a (assoc name (spot-attrs s))]) (and a (fourth a))))
(define (says-itself? s which) (or (raw s (symbol->string which)) (regexp-match? (says-rx which) (or (raw s "style") ""))))
;; Where the file says it, or where it is stronger than the file's rules.
(define (color-changes s which to ruled?)
  (define name (symbol->string which))
  (define style (raw s "style"))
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
      [(not (thing-words v place)) "These words are in several pieces, which Rackmac cannot change yet."]
      [(not (regexp-match? #px"\\S" words)) "Type some words, or delete the text."]
      [else
       (define range (first (word-ranges v s)))
       ;; a length that the old words were made to fit would squeeze the new ones
       (define fitted (let look ([s s]) (append (value-change s "textLength" #f) (append-map look (spot-kids s)))))
       (with-changes (things-bytes v) (cons (list (car range) (cdr range) (written words)) fitted))])))

;; ---- taking out and putting in ----------------------------------------------------------------------

(define (prefix-of v) (let ([m (regexp-match #rx"^(.*:)" (spot-name (things-root v)))]) (if m (second m) "")))
(define (things-without v place)
  (with-thing (v place p s)
    (define bs (things-bytes v))
    (define line (let back ([i (spot-from s)]) (cond [(= i 0) (spot-from s)] [(memv (bytes-ref bs (sub1 i)) '(9 13 32)) (back (sub1 i))] [(= (bytes-ref bs (sub1 i)) 10) (sub1 i)] [else (spot-from s)])))
    (define names (let look ([s s]) (append (let ([id (raw s "id")]) (if id (list id) '())) (append-map look (spot-kids s)))))
    (define (used? id) (let ([rx (byte-regexp (bytes-append #"#" (regexp-quote (string->bytes/latin-1 id)) #"[\"')&]"))]) (or (regexp-match? rx bs 0 (spot-from s)) (regexp-match? rx bs (spot-to s)))))
    (cond
      ;; other things are made of it: it stays in the file and does not show here
      [(ormap used? names)
       (define tag (string->bytes/latin-1 (string-append (prefix-of v) "defs")))
       (with-changes bs (list (list (spot-from s) (spot-from s) (bytes-append #"<" tag #">")) (list (spot-to s) (spot-to s) (bytes-append #"</" tag #">"))))]
      [else (with-changes bs (list (list line (spot-to s) #"")))])))

(define-values (usual-fill usual-line usual-words) (values "#dbe9f9" "#2f6fb5" "#202124"))
(define (things-with-added v form)
  (define d (things-drawing v))
  (define root (things-root v))
  (define back (or (matrix-inverse (things-units v)) unmoved))
  (define-values (wide high) (values (drawing-width d) (drawing-height d)))
  (define-values (cx cy) (matrix-at back (/ wide 2) (/ high 2)))
  (define k (matrix-growth back))
  (define size (* k (min wide high)))
  (define write (number-writer v (/ 1 k)))
  (define-values (w h) (values (* 0.4 size) (* 0.25 size)))
  (define-values (x y) (values (- cx (/ w 2)) (- cy (/ h 2))))
  (define line (write (* 0.008 size)))
  (define (tag name attrs [inside #f])
    (define its (string-append (prefix-of v) name))
    (bytes-append #"<" (string->bytes/latin-1 its) (apply bytes-append (for/list ([a (in-list attrs)]) (bytes-append #" " (string->bytes/latin-1 (car a)) #"=\"" (written (cdr a)) #"\"")))
                  (if inside (bytes-append #">" (written inside) #"</" (string->bytes/latin-1 its) #">") #"/>")))
  (define filled (cons "style" (format "fill:~a;stroke:~a;stroke-width:~a" usual-fill usual-line line)))
  (define lined (cons "style" (format "fill:none;stroke:~a;stroke-width:~a;stroke-linecap:round;stroke-linejoin:round" usual-line line)))
  (define box (list (cons "x" (write x)) (cons "y" (write y)) (cons "width" (write w)) (cons "height" (write h))))
  (define new
    (match form
      ['rectangle (tag "rect" (append box (list filled)))]
      ['rounded (tag "rect" (append box (list (cons "rx" (write (* 0.15 h))) filled)))]
      ['oval (tag "ellipse" (list (cons "cx" (write cx)) (cons "cy" (write cy)) (cons "rx" (write (/ w 2))) (cons "ry" (write (/ h 2))) filled))]
      ['line (tag "line" (list (cons "x1" (write x)) (cons "y1" (write cy)) (cons "x2" (write (+ x w))) (cons "y2" (write cy)) lined))]
      ['arrow (tag "path" (list (cons "data-rackmac" "arrow") (cons "d" (arrow-words write x cy (+ x w) cy (* 0.05 size))) lined))]
      [(cons 'words (? string? words))
       (tag "text" (list (cons "x" (write cx)) (cons "y" (write cy)) (cons "text-anchor" "middle") (cons "style" (format "fill:~a;stroke:none;font-family:sans-serif;font-size:~apx" usual-words (write (* 0.06 size))))) words)]))
  (define bs (things-bytes v))
  (define place (list (length (spot-kids root))))
  (values
   (cond
     [(= (spot-close root) (spot-to root))       ; <svg/>
      (define slash (let find ([i (sub1 (spot-open root))]) (if (= (bytes-ref bs i) 47) i (find (sub1 i)))))
      (with-changes bs (list (list slash (spot-to root) (bytes-append #">" new #"</" (string->bytes/latin-1 (spot-name root)) #">"))))]
     [else
      ;; on a line of its own where the file has lines
      (define after (let find ([i (spot-close root)]) (if (and (> i 0) (memv (bytes-ref bs (sub1 i)) '(9 10 13 32))) (find (sub1 i)) i)))
      (define gap (match (regexp-match #px#"\n([ \t]*)<[^\n]*$" bs 0 after) [(list _ in) (bytes-append #"\n" in)] [_ #""]))
      (with-changes bs (list (list after after (bytes-append gap new))))])
   place))
;; From the root's units to the drawing's: what the things right in it have.
(define (things-units v) (part-matrix (named v '())))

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
