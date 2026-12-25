#lang racket/base
;; The things in an SVG file's drawing (docs/SVG.md, "Changing one"): which there are, which is at a point, and what each is. Pure. For edit.rkt and diagram.rkt, which
;; change them; what others may use of this is in their contracts.
;;
;; A thing is named by its place: the numbers of the elements that lead to it from the root, from 0.
;; What Rackmac makes itself says so in an attribute, data-rackmac:
;;   shape   a group of two, a shape and the words in it, which is one thing
;;   group   a group that a person made, which is one thing also when it holds all there is
;;   arrow   a path that is a straight line with a head;  elbow: one with corners
;; A line or one of these paths may have data-from and data-to, the ids of what its ends are attached to.
(require racket/contract/base racket/list racket/match racket/math racket/string "bounds.rkt" "drawing.rkt" "outline.rkt" "reader.rkt" "source.rkt" "steps.rkt" "style.rkt" "tree.rkt" "values.rkt")
(provide (all-defined-out) (struct-out part) ops-box)
(define place/c (listof exact-nonnegative-integer?))
(define sides/c (list/c real? real? real? real?))       ; left, top, right and bottom
(define point/c (cons/c real? real?))
(define result/c (or/c string? bytes?))        ; the file with the change, or why there is none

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
               (if (and (group? p) (hash-ref kids (part-place p) #f) (not (attr p 'data-rackmac)) (or (null? (cdr its)) (layer? p) (equal? (part-name p) "svg"))) (open (part-place p)) (list (part-place p)))))))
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
  (define its-leaf (or (hit (lambda (p) (if (or (equal? (part-name p) "line") (lines? p)) reach 0))) (and (> reach 0) (hit (lambda (_) reach)))))
  ;; a shape and its words are one
  (define leaf (and its-leaf (or (for/first ([n (in-range 1 (length its-leaf))] #:when (shape-in v (take its-leaf n))) (take its-leaf n)) its-leaf)))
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

;; Of a shape with words, the place of the shape in it; else #f.
(define (shape-in v place)
  (define p (named v place))
  (and p (equal? (part-name p) "g") (equal? (attr p 'data-rackmac) "shape")
       (= (length (spot-kids (spot-of v place))) 2)
       (let ([text (named v (append place '(1)))]) (and text (equal? (part-name text) "text")))
       (named v (append place '(0)))
       (append place '(0))))
(define (text-in place) (append place '(1)))
;; What an end of a line is attached to of it.
(define (anchor-of v place) (or (shape-in v place) place))

(define (thing-box v place) (let ([p (named v (anchor-of v place))]) (and p (ops-box (part-ops p) #:guess? #t))))
(define (thing-kind v place) (let ([p (named v (anchor-of v place))]) (and p (if (own-line? p) "arrow" (part-name p)))))
(define (thing-form? v place) (let ([p (named v place)]) (and p (member (part-name p) '("text" "image" "use" "circle" "switch" "foreignObject")) #t)))
(define (thing-movable? v place) (let ([p (named v place)]) (and p (movable? p))))
;; Its place can be said in its attributes, and is not said by a style, which would be stronger.
(define (movable? p) (not (or (hash-ref (part-ruled p) 'transform #f) (regexp-match? #px"(?i:(^|;)\\s*transform\\s*:)" (or (attr p 'style) "")))))
(define (origin? p) (and (style-ref (part-style p) 'transform-origin) #t))
;; Whether something of it is made from its units, and would not go along with its numbers.
(define (linked? p) (for/or ([k '(fill stroke clip-path mask filter marker-start marker-mid marker-end)]) (regexp-match? #rx"url" (or (style-ref (part-style p) k) ""))))
(define (attr p name) (node-attr (part-node p) name))
(define (whole-matrix p) (matrix-times (part-matrix p) (part-own p)))

;; A path that Rackmac made as a line: its points, and how long its head is, or #f without one. Or #f.
(define (own-path p)
  (and (equal? (part-name p) "path") (member (attr p 'data-rackmac) '("arrow" "elbow"))
       (match (path-in (or (attr p 'd) ""))
         [(list (list 'move x y) (list 'line xs ys) ..1) (cons (cons (cons x y) (map cons xs ys)) #f)]
         [(list (list 'move x y) (list 'line xs ys) ..1 (list 'move hx hy) (list 'line tx ty) (list 'line _ _))
          (cons (cons (cons x y) (map cons xs ys)) (sqrt (+ (sqr (- tx hx)) (sqr (- ty hy)))))]
         [_ #f])))
(define (own-line? p) (and (own-path p) #t))
(define (plain-number p name) (let ([s (attr p name)]) (cond [(not s) 0.0] [(regexp-match? #px"^\\s*[-+.0-9eE]+\\s*(px)?\\s*$" s) (length-in s)] [else #f])))
(define (own-ends p)       ; in its own units
  (cond
    [(equal? (part-name p) "line") (let ([all (for/list ([k '(x1 y1 x2 y2)]) (plain-number p k))]) (and (andmap values all) all))]
    [(own-path p) => (lambda (its) (match-let ([(cons (list from _ ... to) _) its]) (list (car from) (cdr from) (car to) (cdr to))))]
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
  (cond [(shape-in v place) (words-in-shape v place)]
        [else (and s (not spread?) (= (length (word-ranges v s)) 1) (string-normalize-spaces (node-text (part-node p))))]))
;; They stand in lines, each an element.
(define (words-in-shape v place)
  (define n (part-node (named v (text-in place))))
  (string-normalize-spaces (if (null? (node-elements n)) (node-text n) (string-join (map node-text (node-elements n)) " "))))
;; Whether it is a shape that words can be put into, or has them.
(define (thing-holds-words? v place)
  (define p (named v place))
  (and p (or (and (shape-in v place) #t) (and (member (part-name p) '("rect" "circle" "ellipse" "polygon")) (movable? p) #t))))
;; Where words that show stand in the file, in it or in what is in it.
(define (word-ranges v s)
  (define bs (things-bytes v))
  (append (filter (lambda (r) (regexp-match? #px#"\\S" bs (car r) (cdr r))) (spot-texts s))
          (append-map (lambda (k) (word-ranges v k)) (spot-kids s))))

(define (thing-color v place which)
  (for/or ([p (in-list (painted-parts v place which))])
    (define c (style-color (part-style p) which))
    (and c (string-append "#" (substring (color-text (list (first c) (second c) (third c) 1)) 3)))))

;; Those in it that have a line that shows, or that are words; and how thick the line of the first is or how large its letters are, in the drawing's units, or #f for none.
(define (sized-parts v place which)
  (if (eq? which 'stroke-width)
      (filter (lambda (p) (not (or (member (part-name p) '("text" "image" "use" "foreignObject")) (string-ci=? "none" (style-ref (part-style p) 'stroke "none"))))) (painted-parts v place 'stroke))
      (filter (lambda (p) (and (equal? (part-name p) "text") (or (equal? (part-place p) place) (inside? (part-place p) place)))) (things-parts v))))
(define (thing-size v place which)
  (for/first ([p (in-list (sized-parts v place which))])
    (define its (if (eq? which 'font-size) (style-size (part-style p)) (numbers-in (style-ref (part-style p) 'stroke-width "1"))))
    (* (matrix-growth (whole-matrix p)) (cond [(number? its) its] [(pair? its) (car its)] [else 1.0]))))

;; The parts that a color is for: the one itself, or of a group those in it that have such a color.
(define (painted-parts v place which)
  (define p (named v (anchor-of v place)))
  (cond
    [(not p) '()]
    [(not (or (group? p) (equal? (part-name p) "switch"))) (list p)]
    [else (filter (lambda (q) (and (inside? (part-place q) place) (not (group? q)) (not (words-of-shape? v (part-place q))) (member (part-name q) '("path" "rect" "circle" "ellipse" "line" "polyline" "polygon" "text" "use"))
                                   (let ([its (style-ref (part-style q) which)]) (and its (not (string-ci=? its "none"))))))
                  (things-parts v))]))
(define (words-of-shape? v place) (and (> (length place) 1) (= (last place) 1) (shape-in v (drop-right place 1)) #t))
(define (raw s name) (let ([a (assoc name (spot-attrs s))]) (and a (fourth a))))
(define (prefix-of v) (let ([m (regexp-match #rx"^(.*:)" (spot-name (things-root v)))]) (if m (second m) "")))
(define (drawing-page v) (let ([d (things-drawing v)]) (list 0.0 0.0 (drawing-width d) (drawing-height d))))
;; From the root's units to the drawing's: what the things right in it have.
(define (things-units v) (part-matrix (named v '())))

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
