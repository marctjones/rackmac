#lang racket/base
;; An SVG file as what is drawn of it (docs/SVG.md). Nothing in the file is run, and nothing outside it is looked at: a link leads to an id in the same file or
;; to a picture inside it. The work is bounded by how many elements are drawn, each use of one again counted, and by how many steps that makes.
(require racket/contract/base racket/list racket/match racket/string file/gunzip net/base64
         "bounds.rkt" "css.rkt" "drawing.rkt" "effects.rkt" "outline.rkt" "steps.rkt" "style.rkt" "tree.rkt" "values.rkt")
(provide
 (contract-out
  [read-svg (-> bytes? drawing?)]                                             ; exn:fail:user says why it cannot be shown
  ;; The same, with a part for the root and each element that is drawn where it stands, none before what it is in; and the file's tree.
  [read-svg-parts (-> bytes? (values drawing? (listof part?) node?))]
  ;; place: the numbers of the elements that lead to it from the root, from 0. matrix: from the units round it to the drawing's; own: from its own to those round it.
  ;; ops: what is drawn of it. ruled: what the file's rules say of it, a property's name -> #t, or 'must for what is !important.
  [struct part ([place (listof exact-nonnegative-integer?)] [name string?] [node node?] [matrix matrix/c] [own matrix/c] [ops list?] [style style/c] [ruled hash?])]))
(struct part (place name node matrix own ops style ruled))

(define most-elements 200000)
(define most-steps 1500000)
(define most-deep 200)
(define most-side 20000)

;; ids: id -> node. wide, high: of what a percentage is. near: how far a curve may be from its place. chain: the ids that are being drawn, so that
;; none is drawn inside itself. within: the elements round, as css.rkt has them. left, steps: boxes, what may still be drawn. missing: a mutable set.
;; pictures: a mutable table, node -> the bytes in it, so that one that is used again is read once. parents: node -> what it is in. looks: node -> its style and
;; what it is in as css.rkt has it, for what is drawn by its name and looks as where it stands. seen: #f, or a box for the parts, with places: node -> its place.
(struct around (ids rules wide high near chain within left steps made missing pictures parents looks seen places))
(define (note! a what) (hash-set! (around-missing a) what #t))
(define (spend! a)
  (define left (around-left a))
  (set-box! left (sub1 (unbox left)))
  (when (or (negative? (unbox left)) (> (length (around-within a)) most-deep)) (too-much)))
(define (too-much) (raise-user-error "This drawing has too much in it to be shown."))
(define many-steps 200000)
;; Curves get fewer corners as there is more in the drawing, so that a large map shows.
(define (coarser a) (expt 4 (quotient (unbox (around-steps a)) many-steps)))
(define (count! a n)
  (define all (+ (unbox (around-steps a)) n))
  (when (> all most-steps) (too-much))
  (set-box! (around-steps a) all))
;; Masks, layers, effects and what else takes room for its pixels, which a small file can ask for again and again.
(define most-made 10000)
(define (made! a)
  (define all (add1 (unbox (around-made a))))
  (when (> all most-made) (too-much))
  (set-box! (around-made a) all))
(define (deeper a n) (struct-copy around a [within (cons (element-key n) (around-within a))]))

(define (read-svg bytes) (read-all (tree-of bytes) #f))
(define (read-svg-parts bytes)
  (define seen (box '()))
  (define tree (tree-of bytes))
  (define d (read-all tree seen))
  (values d (reverse (unbox seen)) tree))
(define (read-all tree seen)
  (define missing (make-hash))
  (define-values (steps made) (values (box 0) (box 0)))
  (define-values (w h title ops) (drawing-in tree (box most-elements) steps made missing '() (lambda (w h) (values w h (min 1.0 (/ most-side (max w h))))) seen))
  (drawing w h title ops (sort (hash-keys missing) string<?) (unbox steps)))
(define (tree-of bytes)
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:user? e)))) (lambda (_) (raise-user-error "This drawing cannot be shown. The file is damaged."))])
    (read-tree bytes)))

;; What is drawn of a file, whose root this is. sized: takes the size it asks for, and gives how wide and high it may be, and how many times as large all of it is.
(define (drawing-in root left steps made missing within sized [seen #f])
  (define ids (make-hash))
  (define parents (make-hasheq))
  (define css (open-output-string))
  (define title (let ([t (findf (lambda (k) (equal? (node-name k) "title")) (node-elements root))]) (and t (string->immutable-string (string-normalize-spaces (node-text t))))))
  (let look ([n root])
    (define id (node-attr n 'id))
    (when (and id (not (hash-has-key? ids id))) (hash-set! ids id n))
    (when (and (member (node-name n) '("style" "other:style")) (regexp-match? #px"^\\s*$|^\\s*(?i:text/css)" (node-attr n 'type ""))) (write-string (node-text n) css) (newline css))
    (for ([k (in-list (node-elements n))]) (hash-set! parents k n) (look k)))
  (define view (view-of root))
  (define (side name) (let ([s (node-attr root name)]) (and s (not (regexp-match? #rx"%" s)) (let ([v (length-in s)]) (and v (positive? v) v)))))
  (define-values (asked-wide asked-high) (values (side 'width) (side 'height)))
  (define-values (wide high)
    (cond [(and asked-wide asked-high) (values asked-wide asked-high)]
          [view (define-values (w h) (values (third view) (fourth view)))
                (cond [asked-wide (values asked-wide (* asked-wide (/ h w)))] [asked-high (values (* asked-high (/ w h)) asked-high)] [else (values w h)])]
          [else (values (or asked-wide 300.0) (or asked-high 150.0))]))
  (define-values (may-wide may-high k) (sized wide high))
  (define-values (w h) (values (max 1e-3 (* k may-wide)) (max 1e-3 (* k may-high))))
  (define a (around ids (read-rules (get-output-string css)) (if view (third view) wide) (if view (fourth view) high) (/ (max w h) 20000) '() within left steps made missing (make-hasheq) parents (make-hasheq) seen (if seen (places-in root) (hasheq))))
  (define style (style-of root first-style (around-rules a) '()))
  (define fit (matrix-times (scaling k k) (matrix-times (moved-by style 'transform (struct-copy around a [wide wide] [high high])) (if view (view-matrix view 0.0 0.0 wide high (node-attr root 'preserveAspectRatio "")) unmoved))))
  (when seen (set-box! seen (list (part '() "svg" root fit unmoved '() style (hasheq)))))
  (define ops (as-one root style fit a (inside root style fit a)))
  ;; a file that says nothing of its size is as large as what is in it
  (define its (and (not asked-wide) (not asked-high) (not view) (ops-box ops #:guess? #t)))
  (define-values (all-wide all-high) (if (and its (> (third its) 1) (> (fourth its) 1)) (values (min (third its) (->fl most-side)) (min (fourth its) (->fl most-side))) (values w h)))
  (define ground (or (style-color style 'background-color) (style-color style 'background)))
  (values all-wide all-high (and title (not (string=? title "")) title)
          (if (and ground (> (fourth ground) 0)) (cons (fill ground (box-steps 0.0 0.0 all-wide all-high)) ops) ops)))
(define (->fl v) (real->double-flonum v))
(define (places-in root)
  (define places (make-hasheq))
  (let look ([n root] [back '()])
    (hash-set! places n (reverse back))
    (for ([k (in-list (node-elements n))] [i (in-naturals)]) (look k (cons i back))))
  places)
;; Kept before what is in it is, so that they are in the file's order. What is drawn by its name does not stand there.
(define (keep-part! n name style m own a draw)
  (define seen (around-seen a))
  (define place (and seen (null? (around-chain a)) (hash-ref (around-places a) n #f)))
  (cond
    [place
     (define before (unbox seen))
     (define ops (draw))
     (define inner (let take ([l (unbox seen)] [out '()]) (if (eq? l before) (reverse out) (take (cdr l) (cons (car l) out)))))
     (unless (null? ops) (set-box! seen (append inner (cons (part place name n m own ops style (ruled-by n (around-rules a) (around-within a))) before))))
     ops]
    [else (draw)]))

;; How something looks that is not drawn where it stands: as it would there. -> its style, and what it is in.
(define (look-of n a)
  (match (hash-ref (around-looks a) n #f)
    [(cons style within) (values style within)]
    [_
     (define parent (hash-ref (around-parents a) n #f))
     (define-values (round within) (if parent (look-of parent a) (values first-style '())))
     (define its (if parent (cons (element-key parent) within) '()))
     (define style (style-of n round (around-rules a) its))
     (hash-set! (around-looks a) n (cons style its))
     (values style its)]))
(define (look n a) (let-values ([(style _) (look-of n a)]) style))

;; The matrix that a property says, about the point that transform-origin says.
(define (moved-by style key a [words (style-ref style key)] #:box [box #f])
  (define m (transform-in words))
  (define origin (style-ref style 'transform-origin))
  (cond
    [(or (not origin) (not words)) m]
    [else
     (match-define (list l t r b) (or box (list 0.0 0.0 (around-wide a) (around-high a))))
     (define all (string-split origin))
     (define (is? w names) (member w names))
     (define-values (x-word y-word)
       (match all
         [(list (and v (or "top" "bottom"))) (values "center" v)]
         [(list v) (values v "center")]
         [(list-rest (and v (or "top" "bottom")) h _) (values h v)]
         [(list-rest h (and v (or "left" "right")) _) (values v h)]
         [(list-rest h v _) (values h v)]
         [_ (values "0" "0")]))
     (define (at word from to)
       (cond [(is? word '("left" "top")) from] [(is? word '("right" "bottom")) to] [(equal? word "center") (/ (+ from to) 2)] [else (+ from (or (length-in word #:whole (- to from)) 0.0))]))
     (define-values (x y) (values (at x-word l r) (at y-word t b)))
     (matrix-times (shift x y) (matrix-times m (shift (- x) (- y))))]))

(define (view-of n)
  (match (numbers-in (node-attr n 'viewBox "")) [(list x y w h) #:when (and (> w 0) (> h 0)) (list x y w h)] [_ #f]))
;; What takes a viewBox into a box, by preserveAspectRatio.
(define (view-matrix view x y w h how)
  (match-define (list vx vy vw vh) view)
  (define-values (kx ky) (values (/ w vw) (/ h vh)))
  (define-values (across down whole?) (place-in how))
  (cond
    [(not across) (matrix-times (shift x y) (matrix-times (scaling kx ky) (shift (- vx) (- vy))))]
    [else
     (define k (if whole? (min kx ky) (max kx ky)))
     (matrix-times (shift (+ x (* across (- w (* k vw)))) (+ y (* down (- h (* k vh))))) (matrix-times (scaling k k) (shift (- vx) (- vy))))]))
(define (place-in how)       ; -> how far across and down, 0 to 1, and whether all of it shows; #f to stretch it
  (define (part m) (case m [("Min") 0.0] [("Max") 1.0] [else 0.5]))
  (match (regexp-match #px"x(Min|Mid|Max)Y(Min|Mid|Max)" how)
    [(list _ x y) (values (part x) (part y) (not (regexp-match? #rx"slice" how)))]
    [_ (if (regexp-match? #rx"none" how) (values #f #f #t) (values 0.5 0.5 (not (regexp-match? #rx"slice" how))))]))

;; ---- elements ---------------------------------------------------------------------------------------

;; What is in n, drawn from the back to the front. m: from its units to the drawing's.
(define (inside n style m a)
  (define its (deeper a n))
  (append* (for/list ([k (in-list (node-elements n))]) (draw k style m its))))

(define passed-over '("defs" "title" "desc" "metadata" "style" "symbol" "linearGradient" "radialGradient" "pattern" "clipPath" "mask" "marker" "filter" "view" "cursor" "font" "font-face"
                             "color-profile" "solidcolor" "hatch" "mesh" "meshgradient"))
(define (draw n round m a)
  (define name (node-name n))
  (cond
    [(or (not name) (member name passed-over)) '()]
    [(string=? name "script") (note! a "scripts, which are never run") '()]
    [(member name '("animate" "animateTransform" "animateMotion" "set" "animateColor")) (note! a "movement") '()]
    [(member name '("audio" "video" "iframe" "canvas")) (note! a "sound and film") '()]
    [else
     (spend! a)
     (define style (style-of n round (around-rules a) (around-within a)))
     (cond
       [(or (equal? (style-ref style 'display) "none") (not (speaks? n))) '()]
       [else
        (define own (moved-by style 'transform a))
        (define here (matrix-times m own))
        (keep-part! n name style m own a (lambda () (let ([ops (drawn n name style here a)]) (if (null? ops) '() (as-one n style here a ops)))))])]))

(define (speaks? n) (regexp-match? #px"^\\s*$|(?i:\\ben)" (node-attr n 'systemLanguage "")))
;; What programs write for those who cannot show a web page's words, or what is there of them.
(define (no-words? n) (and (equal? (node-name n) "text") (regexp-match? #px"^\\s*$|(?i:not supported by viewer|cannot display)|(?:\\.\\.\\.|\u2026)\\s*$" (node-text n))))

(define (drawn n name style m a)
  (define shows? (not (member (style-ref style 'visibility "visible") '("hidden" "collapse"))))
  (define (across key [usual 0.0]) (or (length-in (node-attr n key) #:whole (around-wide a) #:em (style-size style)) usual))
  (define (down key [usual 0.0]) (or (length-in (node-attr n key) #:whole (around-high a) #:em (style-size style)) usual))
  (define (length key) (or (length-in (node-attr n key) #:whole (diagonal a) #:em (style-size style)) 0.0))
  (define (shape steps #:arrows? [arrows? #f]) (if (and shows? (pair? steps)) (shape-ops steps (let ([its (node-attr n 'pathLength)]) (if its (hash-set style 'path-length its) style)) m a arrows?) '()))
  (case name
    [("g" "a") (inside n style m a)]
    [("switch")
     ;; the first that can be shown; words in a web page's layout only when nothing else is there
     (define its (deeper a n))
     (define (extension? k) (let ([v (node-attr k 'requiredExtensions)]) (and v (not (regexp-match? #rx"www.w3.org/1999/xhtml|www.w3.org/TR/SVG11" v)))))
     (define ks (filter (lambda (k) (and (node-name k) (not (extension? k)) (speaks? k))) (node-elements n)))
     (define chosen (or (findf (lambda (k) (not (or (equal? (node-name k) "foreignObject") (no-words? k)))) ks) (findf (lambda (k) (equal? (node-name k) "foreignObject")) ks)))
     (if chosen (draw chosen style m its) '())]
    [("svg") (viewport n n style m a (across 'x) (down 'y) (across 'width (around-wide a)) (down 'height (around-high a)))]
    [("use")
     (define id (local-id n))
     (define target (and id (hash-ref (around-ids a) id #f)))
     (cond
       [(not target) (when (and (node-attr n 'href) (not id)) (note! a "parts of other files")) '()]
       [(member id (around-chain a)) '()]
       [else
        (define at (matrix-times m (shift (across 'x) (down 'y))))
        (define its (deeper (struct-copy around a [chain (cons id (around-chain a))]) n))
        (define round (with-context style style))
        (cond
          [(member (node-name target) '("symbol" "svg"))
           (spend! a)
           (define its-style (style-of target round (around-rules a) (around-within its)))
           (define (side key whole) (or (length-in (node-attr n key) #:whole whole) (length-in (node-attr target key) #:whole whole) whole))
           (define (place key whole) (or (length-in (node-attr target key) #:whole whole) 0.0))
           (define here (matrix-times at (moved-by its-style 'transform a)))
           (if (equal? (style-ref its-style 'display) "none")
               '()
               (as-one target its-style here its
                       (viewport n target its-style here its (place 'x (around-wide a)) (place 'y (around-high a)) (side 'width (around-wide a)) (side 'height (around-high a)))))]
          [else (draw target round at its)])])]
    [("path") (shape (let ([d (node-attr n 'd "")]) (path-in d)) #:arrows? #t)]
    [("rect")
     (define-values (w h) (values (across 'width) (down 'height)))
     (define-values (rx ry) (let ([rx (node-attr n 'rx)] [ry (node-attr n 'ry)]) (values (if (length-in rx) (across 'rx) (down 'ry)) (if (length-in ry) (down 'ry) (across 'rx)))))
     (if (and (> w 0) (> h 0)) (shape (box-steps (across 'x) (down 'y) w h (max 0.0 rx) (max 0.0 ry))) '())]
    [("circle") (let ([r (length 'r)]) (if (> r 0) (shape (oval-steps (across 'cx) (down 'cy) r r)) '()))]
    [("ellipse") (let* ([given? (lambda (k) (let ([v (length-in (node-attr n k))]) (and v (>= v 0))))] [rx (if (given? 'rx) (across 'rx) (down 'ry))] [ry (if (given? 'ry) (down 'ry) (across 'rx))]) (if (and (> rx 0) (> ry 0)) (shape (oval-steps (across 'cx) (down 'cy) rx ry)) '()))]
    [("line") (shape (points-steps (list (across 'x1) (down 'y1) (across 'x2) (down 'y2)) #f) #:arrows? #t)]
    [("polyline") (shape (points-steps (numbers-in (node-attr n 'points "")) #f) #:arrows? #t)]
    [("polygon") (shape (points-steps (numbers-in (node-attr n 'points "")) #t) #:arrows? #t)]
    [("image") (if shows? (picture-ops n style m a (across 'x) (down 'y) (across 'width) (down 'height)) '())]
    [("text") (if shows? (text-ops n style m a) '())]
    [("foreignObject") (if shows? (web-words n style m a (across 'x) (down 'y) (across 'width) (down 'height)) '())]
    [("flowRoot") (when (regexp-match? #px"\\S" (node-text n)) (note! a "flowing words of Inkscape")) '()]      ; most are empty
    [else (note! a (format "elements that Rackmac does not know (~a)" (substring name 0 (min 30 (string-length name))))) '()]))

(define (local-id n) (let ([m (regexp-match #px"^\\s*#(.+?)\\s*$" (node-attr n 'href ""))]) (and m (second m))))
(define (url-id v) (let ([m (and v (regexp-match #px"^\\s*url\\(\\s*[\"']?#([^\"')]+?)\\s*[\"']?\\s*\\)" v))]) (and m (second m))))

;; n: what asks for it, and source: what it has in it, the same one but for a use.
(define (viewport n source style m a x y w h)
  (define view (view-of source))
  (cond
    [(or (<= w 0) (<= h 0)) '()]
    [else
     (define inner (if view (view-matrix view x y w h (node-attr source 'preserveAspectRatio "")) (shift x y)))
     (define ops (inside source style (matrix-times m inner) (struct-copy around a [wide (if view (third view) w)] [high (if view (fourth view) h)])))
     (if (or (null? ops) (member (style-ref style 'overflow "hidden") '("visible" "auto")))
         ops
         (list (clipped (moved-steps m (box-steps x y w h)) ops)))]))

;; ---- drawn as one -----------------------------------------------------------------------------------

(define (as-one n style m a ops)
  ;; of what others are cut to, only the shape counts
  (define clip? (style-ref style 'as-clip))
  (define changed (let ([f (and (not clip?) (style-ref style 'filter))]) (if (and f (not (string=? f "none"))) (filter-with f ops style m a) ops)))
  (define cut (let ([c (style-ref style 'clip-path)]) (if (and c (not (string=? c "none"))) (clip-with c changed m a) changed)))
  (define masked (let ([v (and (not clip?) (style-ref style 'mask))]) (if (and v (url-id v)) (mask-with (url-id v) cut m a) cut)))
  (define opacity (if clip? 1.0 (style-part style 'opacity)))
  (define seen
    (cond [(null? masked) '()]
          [(= opacity 1.0) masked]
          [(= opacity 0.0) '()]
          [(match masked [(list (fill (? list? c) steps)) (list (fill (fainter c opacity) steps))] [_ #f])]
          [else (made! a) (list (group opacity #f #f #f masked))]))
  (define mode (style-ref style 'mix-blend-mode "normal"))
  (cond [(null? seen) '()]
        [(member mode '("multiply" "screen" "overlay" "darken" "lighten" "color-dodge" "color-burn" "hard-light" "soft-light" "difference" "exclusion" "hue" "saturation" "color" "luminosity"))
         (made! a)
         (list (mixed (string->symbol mode) seen))]
        [(and (equal? (style-ref style 'isolation) "isolate") (ormap mixed? seen)) (list (group 1 #f #f #f seen))]
        [else seen]))

;; words: what the property says. What cannot be done to it is said, and then it shows as it is, unless the effects would leave nothing of it to see.
(define (filter-with words ops style m a)
  (define id (url-id words))
  (define n (and id (hash-ref (around-ids a) id #f)))
  (define round (ops-box ops #:guess? #t))
  (match-define (vector A B C D _ _) m)
  (define-values (across down) (values (sqrt (+ (* A A) (* B B))) (sqrt (+ (* C C) (* D D)))))
  (define (note-it! what) (note! a what))
  (cond
    [(or (not round) (and id (not (and n (equal? (node-name n) "filter"))))) ops]
    [n
     (match-define (list l t r b) round)
     (define ns (chain-of n a))
     (define source (or (findf (lambda (n) (pair? (node-elements n))) ns) n))
     (define parts? (not (equal? (from-chain ns 'filterUnits) "userSpaceOnUse")))
     (define-values (w h) (values (- r l) (- b t)))
     (define (place x y w h) (steps-box (moved-steps m (box-steps x y w h))))
     (define (side key usual whole) (or (length-in (from-chain ns key) #:whole (if parts? 1.0 whole)) (* usual (if parts? 1.0 whole))))
     (define-values (x y wide high) (values (side 'x -0.1 (around-wide a)) (side 'y -0.1 (around-high a)) (side 'width 1.2 (around-wide a)) (side 'height 1.2 (around-high a))))
     (define region (if parts? (roomier (list (+ l (* x w)) (+ t (* y h)) (+ l (* (+ x wide) w)) (+ t (* (+ y high) h))) ops) (place x y wide high)))
     (define effects (effects-of source (lambda (e) (look e a)) across down (/ w (max across 1e-9)) (/ h (max down 1e-9)) place note-it!))
     (define first-one (findf (lambda (k) (regexp-match? #rx"^fe" (or (node-name k) ""))) (node-elements source)))
     (define linear? (not (and first-one (equal? (style-ref (look first-one a) 'color-interpolation-filters) "sRGB"))))
     (cond
       [(not effects) ops]
       [(or (null? effects) (>= (first region) (third region)) (>= (second region) (fourth region))) '()]
       [else (made! a)
             (list (filtered effects (map ->fl region) linear? ops (if (uses-source? effects) ops '())))])]
    [else
     (define effects (named-effects words (or (style-color style 'color) '(0 0 0 1)) across down note-it!))
     (define reach (for/fold ([far 0.0]) ([e (in-list (or effects '()))]) (match e [(list _ _ (or 'blur 'offset) x y) (+ far (* 3 (max (abs x) (abs y))))] [_ far])))
     (cond [(or (not effects) (null? effects)) ops]
           [else (made! a)
                 (match-define (list l t r b) round)
                 (list (filtered effects (map ->fl (roomier (list (- l reach) (- t reach) (+ r reach) (+ b reach)) ops)) #f ops ops))])]))
;; A box round words is a guess, and none of them may be cut off.
(define (roomier box ops)
  (match-define (list l t r b) box)
  (cond [(ops-box ops) box]
        [else (define more (* 0.5 (- b t))) (list (- l (- r l) more) (- t more) (+ r (- r l) more) (+ b more))]))
(define (fainter c opacity) (list (first c) (second c) (third c) (* opacity (fourth c))))

(define shapes '("path" "rect" "circle" "ellipse" "line" "polyline" "polygon" "text" "use"))
(define (clip-with words ops m a)
  (define id (url-id words))
  (define n (and id (hash-ref (around-ids a) id #f)))
  (cond
    [(not id) (note! a "a shape that something is cut to") ops]
    [(or (not n) (not (equal? (node-name n) "clipPath")) (member id (around-chain a))) ops]
    [(null? ops) '()]
    [else
     (define its (struct-copy around a [chain (cons id (around-chain a))]))
     (define style (look n a))
     (define at (units n 'clipPathUnits "userSpaceOnUse" ops m (moved-by style 'transform a)))
     (define cover (clip-shapes (inside (struct-copy node n [kids (filter (lambda (k) (and (node? k) (member (node-name k) shapes))) (node-kids n))]) (hash-set (hash-remove style 'opacity) 'as-clip "yes") at its)))
     (made! a)
     (define cut
       (match cover
         [(list (fill _ steps)) (clipped steps ops)]
         ['() #f]
         [_ (group 1 #f cover #f ops)]))
     (define more (style-ref style 'clip-path))
     (cond [(not cut) '()] [(and more (url-id more)) (clip-with more (list cut) m its)] [else (list cut)])]))
;; All of a shape lets show, whatever its colour is, and lines do not count.
(define (clip-shapes ops)
  (append* (for/list ([o (in-list ops)])
             (match o
               [(fill _ steps) (list (fill '(0 0 0 1) steps))]
               [(mixed _ ops) (clip-shapes ops)]
               [(filtered _ _ _ ops _) (clip-shapes ops)]
               [(group _ clip cover by-light? ops) (let ([its (clip-shapes ops)]) (if (null? its) '() (list (group 1 clip cover by-light? its))))]
               [_ (list o)]))))
;; To a shape, or to a box where it is one that stands straight.
(define (clipped steps ops)
  (define box (straight-box steps))
  (if box (group 1 box #f #f ops) (group 1 #f (list (fill '(0 0 0 1) steps)) #f ops)))
(define (straight-box steps)
  (match steps
    [(list (list 'move x0 y0) (list 'line x1 y1) (list 'line x2 y2) (list 'line x3 y3) back ...)
     (define (near? a b) (< (abs (- a b)) 1e-6))
     (and (andmap (lambda (s) (or (eq? (car s) 'close) (equal? s (list 'line x0 y0)))) back)
          (or (and (near? y0 y1) (near? x1 x2) (near? y2 y3) (near? x3 x0)) (and (near? x0 x1) (near? y1 y2) (near? x2 x3) (near? y3 y0)))
          (steps-box (take steps 4)))]
    [_ #f]))

(define (mask-with id ops m a)
  (define n (hash-ref (around-ids a) id #f))
  (cond
    [(or (null? ops) (not n) (not (equal? (node-name n) "mask")) (member id (around-chain a))) ops]
    [else
     (define its (struct-copy around a [chain (cons id (around-chain a))]))
     (define style (look n a))
     (define cover (inside n style (units n 'maskContentUnits "userSpaceOnUse" ops m) its))
     (made! a)
     (define parts? (not (equal? (node-attr n 'maskUnits) "userSpaceOnUse")))
     (define (side key usual whole) (or (length-in (node-attr n key) #:whole (if parts? 1.0 whole)) (* usual (if parts? 1.0 whole))))
     (define-values (x y w h) (values (side 'x -0.1 (around-wide a)) (side 'y -0.1 (around-high a)) (side 'width 1.2 (around-wide a)) (side 'height 1.2 (around-high a))))
     (define exact (moved-steps (if parts? (units n 'maskUnits "objectBoundingBox" ops m) m) (box-steps x y (max 0.0 w) (max 0.0 h))))
     (define region (match (and parts? (not (ops-box ops)) (steps-box exact)) [(? list? box) (match-let ([(list l t r b) (roomier box ops)]) (box-steps l t (- r l) (- b t)))] [_ exact]))
     (define shows (group 1 #f cover (not (equal? (style-ref style 'mask-type) "alpha")) ops))
     (define more (style-ref style 'mask))
     (cond [(or (null? cover) (null? region)) '()]
           [else (define cut (list (clipped region (list shows))))
                 (if (and more (url-id more)) (mask-with (url-id more) cut m its) cut)])]))
;; The matrix for what is said in parts of the box round what is drawn, where n says that it is. its: what n itself says of its place.
(define (units n key usual ops m [its unmoved])
  (define b (and (string=? (node-attr n key usual) "objectBoundingBox") (own-box ops m)))
  (define at (matrix-times m its))
  (if b (matrix-times at (matrix-times (shift (first b) (second b)) (scaling (- (third b) (first b)) (- (fourth b) (second b))))) at))
;; The box in the units that m is for, in which it stands straight, however it is turned in the drawing.
(define (own-box ops m)
  (define back (matrix-inverse m))
  (match-define (vector _ b c _ _ _) m)
  (cond [(not back) #f]
        [(= 0.0 b c) (match (ops-box ops #:guess? #t) [(list l t r d) (steps-box (moved-steps back (box-steps l t (- r l) (- d t))))] [_ #f])]
        [else (ops-box (moved-ops back ops) #:guess? #t)]))
;; ---- shapes -----------------------------------------------------------------------------------------

(define most-reach 1e8)
(define (kept a steps)       ; counted, and nothing that is out of all bounds
  (count! a (length steps))
  (if (for*/and ([s (in-list steps)] [v (in-list (cdr s))]) (< (- most-reach) v most-reach)) steps '()))

(define paints '("fill" "stroke" "markers"))
(define (paint-order words)
  (define its (string-split words))
  (if (and (andmap (lambda (w) (member w paints)) its) (not (check-duplicates its))) (append its (remove* its paints)) paints))
(define (shape-ops steps style m a arrows?)
  (define grow (matrix-growth m))
  (define near (/ (* (around-near a) (coarser a)) (max grow 1e-9)))
  (define clip? (style-ref style 'as-clip))
  (define known-box (box #f))
  (define (its-box)
    (unless (unbox known-box) (set-box! known-box (steps-box (append* (for/list ([p (in-list (flat-parts steps near))]) (points-steps (append-map (lambda (q) (list (car q) (cdr q))) (cdr p)) #f))))))
    (unbox known-box))
  (define (painted key opacity-key steps)
    (define its (kept a (moved-steps m steps)))
    (if (null? its) '() (paint-ops (style-ref style key) style key (style-part style opacity-key) its-box its m a)))
  (define evenodd? (equal? (style-ref style (if clip? 'clip-rule 'fill-rule)) "evenodd"))
  (define inside-of (if (or clip? (paints? style 'fill)) (painted (if clip? 'color 'fill) 'fill-opacity (if evenodd? (evenodd-steps steps near) steps)) '()))
  (define line
    (cond
      [(or clip? (not (paints? style 'stroke))) '()]
      [else
       (define width (or (length-in (style-ref style 'stroke-width "1") #:whole (diagonal a) #:em (style-size style)) 1.0))
       (define its (if (equal? (style-ref style 'vector-effect) "non-scaling-stroke") (/ width (max grow 1e-9)) width))
       (define whole (diagonal a))
       (define (long s) (length-in s #:whole whole #:em (style-size style)))
       ;; where the file says how long the outline is, the dashes are in its measure
       (define measure
         (let ([said (style-ref style 'path-length)])
           (define its (and said (number-in said)))
           (if (and its (> its 0)) (/ (for/sum ([p (in-list (flat-parts steps near))]) (outline-long p)) its) 1.0)))
       (define dashes
         (let ([all (map long (string-split (style-ref style 'stroke-dasharray "none") #px"[\\s,]+"))])
           (if (and (andmap values all) (andmap (lambda (v) (>= v 0)) all) (> (apply + all) 0)) (map (lambda (v) (* v measure)) all) '())))
       (if (> its 0)
           (painted 'stroke 'stroke-opacity
                    (stroke-steps steps its #:near near #:dashes dashes #:offset (* measure (or (long (style-ref style 'stroke-dashoffset)) 0.0))
                                  #:cap (match (style-ref style 'stroke-linecap) ["round" 'round] ["square" 'square] [_ 'butt])
                                  #:join (match (style-ref style 'stroke-linejoin) ["round" 'round] ["bevel" 'bevel] [_ 'miter])
                                  #:limit (or (number-in (style-ref style 'stroke-miterlimit)) 4)))
           '())]))
  (define heads (if (and arrows? (not clip?)) (arrow-ops steps style m a) '()))
  (append* (for/list ([part (in-list (paint-order (style-ref style 'paint-order "")))]) (case part [("fill") inside-of] [("stroke") line] [else heads]))))
(define (outline-long part)
  (define points (if (and (car part) (pair? (cdr part))) (append (cdr part) (list (cadr part))) (cdr part)))
  (if (null? points) 0 (for/sum ([p (in-list points)] [q (in-list (cdr points))]) (sqrt (+ (expt (- (car q) (car p)) 2) (expt (- (cdr q) (cdr p)) 2))))))
(define (diagonal a) (/ (sqrt (+ (* (around-wide a) (around-wide a)) (* (around-high a) (around-high a)))) (sqrt 2.0)))
(define (paints? style key) (let ([v (style-ref style key)]) (and v (not (string-ci=? v "none")))))

;; Arrowheads, and whatever else a file puts at the corners of a line.
(define (arrow-ops steps style m a)
  (define ids (for/list ([k (in-list '(marker-start marker-mid marker-end))]) (url-id (style-ref style k))))
  (cond
    [(not (ormap values ids)) '()]
    [else
     (define at (corners steps))
     (define last-one (sub1 (length at)))
     (append*
      (for/list ([c (in-list at)] [i (in-naturals)])
        (append (if (zero? i) (arrow (first ids) c 'start style m a) '())
                (if (< 0 i last-one) (arrow (second ids) c 'middle style m a) '())
                (if (= i last-one) (arrow (third ids) c 'end style m a) '()))))]))
(define (arrow id c where style m a)
  (define n (and id (hash-ref (around-ids a) id #f)))
  (cond
    [(or (not n) (not (equal? (node-name n) "marker")) (member id (around-chain a))) '()]
    [else
     (spend! a)
     (match-define (vector x y comes goes) c)
     (define (middle p q) (let ([d (- q p)]) (+ p (/ (cond [(> d 180) (- d 360)] [(< d -180) (+ d 360)] [else d]) 2))))
     (define way (cond [(and comes goes) (middle comes goes)] [else (or comes goes 0.0)]))
     (define angle
       (match (node-attr n 'orient "0")
         ["auto" way]
         ["auto-start-reverse" (if (eq? where 'start) (+ way 180.0) way)]
         [(pregexp #px"^\\s*([-+.0-9eE]+)\\s*(deg|rad|grad|turn)?\\s*$" (list _ number unit))
          (* (or (number-in number) 0.0) (case unit [("rad") 57.29577951308232] [("grad") 0.9] [("turn") 360.0] [else 1.0]))]
         [_ 0.0]))
     (define width (if (equal? (node-attr n 'markerUnits) "userSpaceOnUse") 1.0 (or (length-in (style-ref style 'stroke-width "1")) 1.0)))
     (define-values (w h) (values (or (length-in (node-attr n 'markerWidth)) 3.0) (or (length-in (node-attr n 'markerHeight)) 3.0)))
     (define view (view-of n))
     (define fit (if view (view-matrix view 0.0 0.0 w h (node-attr n 'preserveAspectRatio "")) unmoved))
     (define (ref key) (match (node-attr n key "0") [(or "left" "top") 0.0] ["center" (/ (if view (list-ref view (if (eq? key 'refX) 2 3)) w) 2)] [v (or (length-in v) 0.0)]))
     (define-values (rx ry) (matrix-at fit (ref 'refX) (ref 'refY)))
     (define its (struct-copy around a [chain (cons id (around-chain a))]))
     (define its-look (look n a))
     (define at (matrix-times m (matrix-times (shift x y) (matrix-times (turning angle) (matrix-times (scaling width width) (shift (- rx) (- ry)))))))
     (cond
       [(or (<= w 0) (<= h 0)) '()]
       [else
        (define ops (inside n (with-context its-look style) (matrix-times at fit) (if view (struct-copy around its [wide (third view)] [high (fourth view)]) its)))
        ;; nothing of it shows outside its box; most have nothing there
        (define frame (moved-steps at (box-steps 0.0 0.0 w h)))
        (define all (ops-box ops #:guess? #t))
        (define room (steps-box frame))
        (cond [(or (null? ops) (member (style-ref its-look 'overflow "hidden") '("visible" "auto"))) ops]
              [(and all (straight-box frame) (>= (first all) (- (first room) 1e-6)) (>= (second all) (- (second room) 1e-6)) (<= (third all) (+ (third room) 1e-6)) (<= (fourth all) (+ (fourth room) 1e-6))) ops]
              [(and all (not (straight-box frame)) (let ([in (matrix-inverse at)]) (and in (let ([b (steps-box (moved-steps in (box-steps (first all) (second all) (- (third all) (first all)) (- (fourth all) (second all)))))]) (and (>= (first b) (* -0.25 w)) (>= (second b) (* -0.25 h)) (<= (third b) (* 1.25 w)) (<= (fourth b) (* 1.25 h))))))) ops]
              [else (made! a) (list (clipped frame ops))])])]))
(define (with-context style from) (hash-set* style 'context-stroke (solid from 'stroke) 'context-fill (solid from 'fill)))
(define (solid style key)
  (define v (style-ref style key "none"))
  (cond [(string-ci=? v "currentcolor") (style-ref style 'color "black")]
        [(regexp-match #rx"^context-(?:fill|stroke)$" v) => (lambda (w) (style-ref style (string->symbol (car w)) "none"))]
        [else v]))

;; ---- paint ------------------------------------------------------------------------------------------

;; words: what the file says to fill with. steps: in the drawing's units. its-box: gives the box round the shape in its own.
(define (paint-ops words style key opacity its-box steps m a)
  (define (plain c) (if (and c (> (* opacity (fourth c)) 0)) (list (fill (fainter c opacity) steps)) '()))
  (match words
    [(regexp #rx"^context-(fill|stroke)$" (list whole _)) (let ([w (style-ref style (string->symbol whole) "none")]) (if (regexp-match? #rx"^context-|^none$" w) '() (paint-ops w (hash-set style key w) key opacity its-box steps m a)))]
    [(regexp #rx"^ *url")
     (define id (url-id words))
     (define n (and id (hash-ref (around-ids a) id #f)))
     (define instead (instead-of words style))
     (case (and n (node-name n))
       [("linearGradient" "radialGradient")
        (define paint (gradient-of n opacity its-box m a))
        (when (radial? paint) (made! a))       ; which is worked out for each pixel
        (if paint (list (fill paint steps)) (plain instead))]
       [("pattern") (pattern-ops n opacity its-box steps m a)]
       [else (plain instead)])]
    [_ (plain (style-color style key))]))

;; The color that is said behind a url(), or #f.
(define (instead-of words style)
  (define w (regexp-match #px"\\)\\s*(\\S.*)$" words))
  (and w (if (string-ci=? (second w) "currentcolor") (style-color style 'color) (color-in (second w)))))

;; What an element has itself, or the one that it says it is like.
(define (chain-of n a)
  (let loop ([n n] [out '()])
    (define named (let ([id (local-id n)]) (and id (hash-ref (around-ids a) id #f))))
    (define next (and named (equal? (kind named) (kind n)) named))
    (define all (cons n out))
    (if (and next (not (memq next all)) (< (length all) 20)) (loop next all) (reverse all))))
(define (kind n) (if (member (node-name n) '("linearGradient" "radialGradient")) 'gradient (node-name n)))
(define (from-chain ns key [usual #f]) (or (for/or ([n (in-list ns)]) (node-attr n key)) usual))

(define (gradient-of n opacity its-box m a)
  (define ns (chain-of n a))
  (define stops
    (let ([with (findf (lambda (n) (for/or ([k (in-list (node-elements n))]) (equal? (node-name k) "stop"))) ns)])
      (define-values (out _last)
        (for/fold ([out '()] [last 0.0]) ([k (in-list (if with (node-elements with) '()))] #:when (equal? (node-name k) "stop"))
          (define style (look k a))
          (define c (or (style-color style 'stop-color) '(0 0 0 1)))
          (define at (max last (part-in (let ([v (node-attr k 'offset)]) (and v (regexp-match? #px"^\\s*[-+.0-9eE]+%?\\s*$" v) v)) 0)))
          (values (cons (cons at (fainter c (* opacity (style-part style 'stop-opacity)))) out) at)))
      (reverse out)))
  (define boxed? (not (equal? (from-chain ns 'gradientUnits) "userSpaceOnUse")))
  (define box (and boxed? (its-box)))
  (define (at key usual whole) (or (length-in (from-chain ns key) #:whole (if boxed? 1.0 whole)) (* usual (if boxed? 1.0 whole))))
  (define spread (match (from-chain ns 'spreadMethod) ["repeat" 'repeat] ["reflect" 'reflect] [_ 'pad]))
  (define style (look n a))
  (define to-shape (matrix-times (if box (matrix-times (shift (first box) (second box)) (scaling (- (third box) (first box)) (- (fourth box) (second box)))) unmoved)
                                 (moved-by style 'transform a (from-chain ns 'gradientTransform) #:box (and boxed? '(0.0 0.0 1.0 1.0)))))
  (define back (matrix-inverse (matrix-times m to-shape)))
  (define last-color (and (pair? stops) (cdr (last stops))))
  (cond
    [(null? stops) #f]
    [(and boxed? (or (not box) (<= (third box) (first box)) (<= (fourth box) (second box)))) #f]      ; as every program does with a level line
    [(or (null? (cdr stops)) (not back)) last-color]
    [(string=? (node-name n) "linearGradient")
     (define-values (x1 y1 x2 y2) (values (at 'x1 0.0 (around-wide a)) (at 'y1 0.0 (around-high a)) (at 'x2 1.0 (around-wide a)) (at 'y2 0.0 (around-high a))))
     (define-values (dx dy) (values (- x2 x1) (- y2 y1)))
     (define size (+ (* dx dx) (* dy dy)))
     (match-define (vector A B C D E F) back)
     (cond [(< size 1e-18) last-color]
           [else (linear (/ (+ (* A dx) (* B dy)) size) (/ (+ (* C dx) (* D dy)) size) (/ (+ (* (- E x1) dx) (* (- F y1) dy)) size) stops spread)])]
    [else
     (define whole (/ (+ (around-wide a) (around-high a)) 2))
     (define-values (cx cy r) (values (at 'cx 0.5 (around-wide a)) (at 'cy 0.5 (around-high a)) (at 'r 0.5 whole)))
     (define-values (fx fy) (values (if (from-chain ns 'fx) (at 'fx 0.5 (around-wide a)) cx) (if (from-chain ns 'fy) (at 'fy 0.5 (around-high a)) cy)))
     ;; it may begin on a circle of its own instead of at a point
     (define from (min 1.0 (/ (at 'fr 0.0 whole) (max r 1e-9))))
     (define its-stops (if (> from 0) (for/list ([s (in-list stops)]) (cons (+ from (* (- 1.0 from) (car s))) (cdr s))) stops))
     (if (<= r 1e-9) last-color (radial back cx cy r fx fy its-stops spread))]))

(define most-tiles 4000)
(define (pattern-ops n opacity its-box steps m a)
  (define ns (chain-of n a))
  (define id (node-attr n 'id))
  (define box (its-box))
  (define boxed? (not (equal? (from-chain ns 'patternUnits) "userSpaceOnUse")))
  (define-values (bw bh) (values (- (third box) (first box)) (- (fourth box) (second box))))
  (define (at key whole) (let ([v (or (length-in (from-chain ns key) #:whole (if boxed? 1.0 whole)) 0.0)]) (if boxed? (* v whole) v)))
  (define-values (x y w h)
    (values (+ (if boxed? (first box) 0.0) (at 'x (if boxed? bw (around-wide a)))) (+ (if boxed? (second box) 0.0) (at 'y (if boxed? bh (around-high a))))
            (at 'width (if boxed? bw (around-wide a))) (at 'height (if boxed? bh (around-high a)))))
  (define source (findf (lambda (n) (pair? (node-elements n))) ns))
  (define turned (let ([m (moved-by (look n a) 'transform a (from-chain ns 'patternTransform) #:box (and boxed? box))]) (if (matrix-inverse m) m unmoved)))
  (define back (matrix-inverse (matrix-times m turned)))
  (cond
    [(or (not source) (not back) (<= w 1e-6) (<= h 1e-6) (member id (around-chain a))) '()]
    [else
     (define its (struct-copy around a [chain (cons id (around-chain a))]))
     (define covered (steps-box (moved-steps back steps)))
     (define-values (i0 j0 i1 j1)
       (values (floor (/ (- (first covered) x) w)) (floor (/ (- (second covered) y) h)) (ceiling (/ (- (third covered) x) w)) (ceiling (/ (- (fourth covered) y) h))))
     (define view (match (numbers-in (from-chain ns 'viewBox "")) [(list a b c d) #:when (and (> c 0) (> d 0)) (list a b c d)] [_ #f]))
     (cond
       [(> (* (- i1 i0) (- j1 j0)) most-tiles) (note! a "a very fine pattern") '()]
       [else
        (define style (look source a))
        (define tile (matrix-times m turned))
        (define-values (tx ty) (values (+ x (* i0 w)) (+ y (* j0 h))))
        (define inner
          (cond [view (view-matrix view tx ty w h (from-chain ns 'preserveAspectRatio ""))]
                [(equal? (from-chain ns 'patternContentUnits) "objectBoundingBox") (matrix-times (shift tx ty) (scaling bw bh))]
                [else (shift tx ty)]))
        (define whole (inside source style (matrix-times tile inner) its))
        ;; nothing need be cut when all of it is in its tile, which is so in most
        (define fits? (match (ops-box (moved-ops back whole))
                        [(list l t r b) (let ([a-bit (* 1e-6 (+ w h))]) (and (>= l (- tx a-bit)) (>= t (- ty a-bit)) (<= r (+ tx w a-bit)) (<= b (+ ty h a-bit))))]
                        [_ #f]))
        (define its-ops (if (or fits? (null? whole)) whole (list (clipped (moved-steps tile (box-steps tx ty w h)) whole))))
        (define size (ops-size its-ops))
        (define ops
          (append*
           (for*/list ([j (in-range 0 (- j1 j0))] [i (in-range 0 (- i1 i0))])
             (cond [(= 0 i j) its-ops]
                   [else (count! a size) (moved-ops (matrix-times tile (matrix-times (shift (* i w) (* j h)) back)) its-ops)]))))
        (define cut (if (null? ops) '() (list (clipped steps ops))))
        (if (or (null? cut) (= opacity 1.0)) cut (list (group opacity #f #f #f cut)))])]))

;; ---- pictures ---------------------------------------------------------------------------------------

(define (picture-ops n style m a x y w h)
  (define href (node-attr n 'href ""))
  (match (regexp-match #px"^\\s*data:([^,]*)," (substring href 0 (min 300 (string-length href))))
    [#f (note! a "pictures from outside the file") '()]
    [(list start how)
     (count! a 500)
     (define bytes
       (hash-ref! (around-pictures a) n
                  (lambda ()
                    (define plain (from-percents (substring href (string-length start))))
                    (define its (if (regexp-match? #rx"base64" how) (base64-decode plain) plain))
                    (if (regexp-match? #rx#"^\37\213" its) (let ([out (or (unpacked its) #"")]) (count! a (quotient (bytes-length out) 50)) out) its))))
     (define-values (across down whole?) (place-in (node-attr n 'preserveAspectRatio "")))
     (cond
       [(looks-like-svg? bytes) (drawing-ops-in bytes m a x y (max 0.0 w) (max 0.0 h) (node-attr n 'preserveAspectRatio "") n)]
       ;; without a size, that of the picture, which is known when it is drawn
       [else (list (photo m (list x y (+ x (max 0.0 w)) (+ y (max 0.0 h))) (if across (list across down whole?) 'fill) bytes
                          (regexp-match? #rx"pixelated|crisp-edges|optimizeSpeed" (style-ref style 'image-rendering ""))))])]))

;; A drawing inside this one: a file of its own, which has to fit in what is left of the bounds. It is in the first one's bytes, so there is no end of them.
(define (drawing-ops-in bytes m a x y w h how n)
  (define-values (its-w its-h _title ops)
    (with-handlers ([exn:fail:user? (lambda (e) (when (regexp-match? #rx"too much" (exn-message e)) (raise e)) (note! a "a damaged drawing inside the drawing") (values 1.0 1.0 #f '()))])
      ;; what it holds costs as much as it is long, so that one in another in another comes to an end
      (count! a (+ 2000 (quotient (bytes-length bytes) 50)))
      (drawing-in (tree-of bytes) (around-left a) (around-steps a) (around-made a) (around-missing a) (cons (element-key n) (around-within a)) (lambda (w h) (values w h 1.0)))))
  (define-values (wide high) (cond [(and (> w 0) (> h 0)) (values w h)] [(> w 0) (values w (* w (/ its-h its-w)))] [(> h 0) (values (* h (/ its-w its-h)) h)] [else (values its-w its-h)]))
  (define at (matrix-times m (view-matrix (list 0.0 0.0 its-w its-h) x y wide high how)))
  (if (null? ops) '() (begin (count! a (ops-size ops)) (list (clipped (moved-steps m (box-steps x y wide high)) (moved-ops at ops))))))
(define (ops-size ops)
  (for/sum ([o (in-list ops)]) (match o [(fill _ steps) (length steps)] [(group _ _ cover _ ops) (+ 10 (if cover (ops-size cover) 0) (ops-size ops))] [(mixed _ ops) (ops-size ops)] [(filtered _ _ _ ops _) (ops-size ops)] [_ 10])))
(define (moved-ops m ops)
  (define back (or (matrix-inverse m) unmoved))
  (define-values (across down) (match m [(vector a b c d _ _) (values (sqrt (+ (* a a) (* b b))) (sqrt (+ (* c c) (* d d))))]))
  (define (moved-paint p)
    (match p
      [(linear a b c stops spread) (match-let ([(vector A B C D E F) back]) (linear (+ (* a A) (* b B)) (+ (* a C) (* b D)) (+ (* a E) (* b F) c) stops spread))]
      [(radial its cx cy r fx fy stops spread) (radial (matrix-times its back) cx cy r fx fy stops spread)]
      [_ p]))
  (define (moved-box b) (match-let ([(list l t r d) b]) (steps-box (moved-steps m (box-steps l t (- r l) (- d t))))))
  (define (long words) (match words [(list (and k (or 'blur 'offset 'grow)) x y more ...) (list* k (* across x) (* down y) more)] [(list 'flood c box) (list 'flood c (and box (moved-box box)))] [_ words]))
  (append*
   (for/list ([o (in-list ops)])
     (match o
       [(fill paint steps) (list (fill (moved-paint paint) (moved-steps m steps)))]
       [(words its x y anchor fit pieces) (list (words (matrix-times m its) x y anchor fit pieces))]
       [(photo its box fit bytes crisp?) (list (photo (matrix-times m its) box fit bytes crisp?))]
       [(mixed mode ops) (list (mixed mode (moved-ops m ops)))]
       [(filtered effects box linear? ops usual) (list (filtered (for/list ([e (in-list effects)]) (list* (first e) (second e) (long (cddr e)))) (moved-box box) linear? (moved-ops m ops) (moved-ops m usual)))]
       [(group opacity clip cover by-light? ops)
        (define its (moved-ops m ops))
        (define covered (if (or cover (< opacity 1)) (list (group opacity #f (and cover (moved-ops m cover)) by-light? its)) its))
        (if clip (match-let ([(list l t r b) clip]) (list (clipped (moved-steps m (box-steps l t (- r l) (- b t))) covered))) covered)]))))

(define (from-percents s)
  (define bs (string->bytes/utf-8 s))
  (if (regexp-match? #rx#"%" bs) (regexp-replace* #px#"%([0-9a-fA-F]{2})" bs (lambda (_ d) (bytes (string->number (bytes->string/latin-1 d) 16)))) bs))
(define most-unpacked (* 32 1024 1024))
(define (unpacked bs)        ; of a gzip file, or #f
  (define out (open-output-bytes))
  (define size 0)
  (define to (make-output-port 'unpacked always-evt
                               (lambda (b from end _wait? _break?)
                                 (set! size (+ size (- end from)))
                                 (when (> size most-unpacked) (error 'unpacked "too large"))
                                 (write-bytes b out from end)
                                 (- end from))
                               void))
  (with-handlers ([exn:fail? (lambda (_) #f)]) (gunzip-through-ports (open-input-bytes bs) to) (get-output-bytes out)))

;; ---- words ------------------------------------------------------------------------------------------

(define (families-of style)
  (for*/list ([f (in-list (string-split (style-ref style 'font-family "") ","))] [name (in-value (string-trim (string-trim f) #px"[\"' ]+"))] #:unless (string=? name "")) (string->immutable-string name)))
(define (weight-of style)
  (match (style-ref style 'font-weight "normal") ["normal" 400] ["bold" 700] ["bolder" 700] ["lighter" 300] [w (let ([n (number-in w)]) (if n (max 1 (min 1000 (inexact->exact (round n)))) 400))]))
(define (piece-of text style color dx dy)
  (piece (string->immutable-string text) (families-of style) (style-size style) (weight-of style) (and (member (style-ref style 'font-style "normal") '("italic" "oblique")) #t)
         (regexp-match? #rx"underline" (style-ref style 'text-decoration "")) color dx dy))
(define (words-color style a)
  (when (and (paints? style 'fill) (paints? style 'stroke) (not (style-ref style 'as-clip))) (note! a "the outline of some words"))
  (cond
    [(style-ref style 'as-clip) '(0 0 0 1)]
    [(not (paints? style 'fill)) (and (paints? style 'stroke) (begin (note! a "words with only an outline") (plain-color style 'stroke 'stroke-opacity a)))]
    [else (plain-color style 'fill 'fill-opacity a)]))
;; One color for words. In a gradient it is the one that is seen best on white, so that they are never lost.
(define (plain-color style key opacity-key a)
  (define words (style-ref style key))
  (define id (url-id words))
  (define opacity (style-part style opacity-key))
  (cond
    [(regexp-match #rx"^context-(?:fill|stroke)$" words) (let ([w (style-ref style (string->symbol words) "none")]) (if (regexp-match? #rx"^context" w) #f (plain-color (hash-set style key w) key opacity-key a)))]
    [id
     (define n (hash-ref (around-ids a) id #f))
     (define g (and n (eq? (kind n) 'gradient) (gradient-of n opacity (lambda () '(0.0 0.0 1.0 1.0)) unmoved a)))
     (define stops (cond [(linear? g) (linear-stops g)] [(radial? g) (radial-stops g)] [g (list (cons 0 g))] [else '()]))
     (define (strength c) (* (fourth c) (- 765 (+ (first c) (second c) (third c)))))
     (cond [(pair? stops) (cdr (argmax (lambda (s) (strength (cdr s))) stops))] [else (fainter (or (instead-of words style) '(0 0 0 1)) opacity)])]
    [else (let ([c (style-color style key)]) (and c (fainter c opacity)))]))
;; How far below the line that is named the words' baseline is, in units.
(define (below style)
  (define size (style-size style))
  (define line (match (style-ref style 'dominant-baseline (style-ref style 'alignment-baseline "auto")) [(or "middle" "central") 0.33] [(or "hanging" "text-before-edge" "text-top" "before-edge") 0.78] [(or "text-after-edge" "ideographic" "after-edge") -0.2] [_ 0.0]))
  (define moved (match (style-ref style 'baseline-shift "0") ["sub" 0.2] ["super" -0.4] ["baseline" 0.0] [v (- (/ (or (length-in v #:whole size #:em size) 0.0) size))]))
  (* size (+ line moved)))

;; Words go on from where the ones before them ended, until an x says where the next are. Each such run is one line.
(define (text-ops n style m a)
  (define lines '())            ; finished, the last first
  (define now #f)               ; (list x y anchor fit), of the line that is being made
  (define pieces '())           ; its pieces, the last first
  (define curved '())           ; lines along a curve
  (define last-space? #t)       ; so that spaces between words are one
  (define y 0.0)                ; where the baseline is, but for what base moved it
  (define base 0.0)             ; how far below, as in small words that stand high
  (define-values (dx dy) (values 0.0 0.0))      ; still to be moved by
  (define (finish!) (when (pair? pieces) (set! lines (cons (cons now pieces) lines))) (set! pieces '()))
  (define (start! x new-y style fit)
    (finish!)
    (set! now (list x new-y (match (style-ref style 'text-anchor) ["middle" 'middle] ["end" 'end] [_ 'start]) fit))
    (set!-values (y base dx dy last-space?) (values new-y 0.0 0.0 0.0 #t)))
  (define (go-down! by) (set! dy (+ dy by)) (set! y (+ y by)))
  (define (put! text style want)
    (define color (and (not (member (style-ref style 'visibility) '("hidden" "collapse"))) (words-color style a)))
    (define keeps? (or (equal? (style-ref style 'space) "preserve") (regexp-match? #rx"^pre" (style-ref style 'white-space ""))))
    (define flat (regexp-replace* #px"\\s" text " "))
    (define one (if keeps? flat (regexp-replace* #rx" +" flat " ")))
    (define kept (if (and last-space? (not keeps?) (string-prefix? one " ")) (substring one 1) one))
    (unless (string=? kept "")
      (set! last-space? (string-suffix? kept " "))
      (set! pieces (cons (piece-of kept style (or color '(0 0 0 0)) dx (+ dy (- want base))) pieces))
      (set!-values (base dx dy) (values want 0.0 0.0))))
  (define (walk n style a)
    (define (places key whole) (for/list ([w (in-list (string-split (node-attr n key "") #px"[\\s,]+"))]) (or (length-in w #:whole whole #:em (style-size style)) 0.0)))
    (define-values (xs ys) (values (places 'x (around-wide a)) (places 'y (around-high a))))
    (cond [(or (pair? xs) (not now)) (start! (if (pair? xs) (car xs) 0.0) (if (pair? ys) (car ys) y) style (length-in (node-attr n 'textLength)))]
          [(pair? ys) (go-down! (- (car ys) y))])
    (match (places 'dx (around-wide a)) ['() (void)] [(cons v _) (set! dx (+ dx v))])
    (match (places 'dy (around-high a)) ['() (void)] [(cons v _) (go-down! v)])
    (define want (below style))
    (define its (deeper a n))
    (for ([k (in-list (node-kids n))] [i (in-naturals)])
      (cond
        ;; a place for each letter, as programs write that take a page apart
        [(and (string? k) (or (pair? (rest-of xs)) (pair? (rest-of ys))))
         (when (zero? i)
           (for ([c (in-string (string-normalize-spaces k))] [i (in-naturals)])
             (define (nth l) (and (< i (length l)) (list-ref l i)))
             (cond [(zero? i) (void)]
                   [(nth xs) => (lambda (x) (start! x (or (nth ys) y) style #f))]
                   [(nth ys) => (lambda (v) (go-down! (- v y)))])
             (set! last-space? #f)
             (put! (string c) style want)))]
        [(string? k) (put! k style want)]
        [(member (node-name k) '("tspan" "a"))
         (spend! a)
         (define look (style-of k style (around-rules a) (around-within its)))
         (unless (equal? (style-ref look 'display) "none") (walk k look its))]
        [(equal? (node-name k) "textPath") (note! a "words along a curve, which are shown straight") (along! k (style-of k style (around-rules a) (around-within its)) its)])))
  ;; straight, from where the curve is half way to its end, the way that it goes there
  (define (along! k style a)
    (define target (let ([id (local-id k)]) (and id (hash-ref (around-ids a) id #f))))
    (define points (append-map cdr (flat-parts (moved-steps (transform-in (and target (node-attr target 'transform))) (path-in (if target (node-attr target 'd "") ""))) 0.5)))
    (define line (string-normalize-spaces (node-text k)))
    (when (and (pair? points) (not (string=? line "")))
      (define middle (list-ref points (quotient (length points) 2)))
      (define-values (from to) (values (first points) (last points)))
      (define angle (if (equal? from to) 0.0 (* 57.29577951308232 (atan (- (cdr to) (cdr from)) (- (car to) (car from))))))
      (define its (piece-of line style (or (words-color style a) '(0 0 0 0)) 0.0 0.0))
      (set! curved (cons (words (matrix-times m (matrix-times (shift (car middle) (cdr middle)) (turning angle))) 0.0 0.0 'middle #f (list its)) curved))))
  (walk n style a)
  (finish!)
  (define all
    (append
     (for*/list ([l (in-list (reverse lines))] [its (in-value (trimmed (reverse (cdr l))))] #:when (pair? its))
       (match-define (list x y anchor fit) (car l))
       (count! a 20)
       (words m x y anchor fit its))
     (reverse curved)))
  (in-its-paint all n style m a))

;; Words in a gradient or a pattern: it is laid over their box, which is a guess, and shows where they are. Those with parts that look otherwise get one color.
(define (in-its-paint all n style m a)
  (define words (style-ref style 'fill "black"))
  (define target (let ([id (url-id words)]) (and id (hash-ref (around-ids a) id #f))))
  (define box (and target (pair? all) (not (style-ref style 'as-clip)) (member (node-name target) '("linearGradient" "radialGradient" "pattern"))
                   (let ([back (matrix-inverse m)]) (and back (ops-box (moved-ops back all) #:guess? #t)))))
  (define (alike? n) (for/and ([k (in-list (node-elements n))]) (and (equal? (style-ref (look k a) 'fill) words) (alike? k))))
  (cond
    [(and box (or (null? (node-elements n)) (alike? n)))
     (match-define (list l t r b) box)
     (define room (* 0.5 (+ (- r l) (- b t))))
     (define around-them (moved-steps m (box-steps (- l room) (- t room) (+ (- r l) room room) (+ (- b t) room room))))
     (define its (paint-ops words style 'fill (style-part style 'fill-opacity) (lambda () box) around-them m a))
     (made! a)
     (cond [(null? its) all] [else (list (group 1 #f (for/list ([w (in-list all)]) (opaque w)) #f its))])]
    [else (when target (note! a "words in more than one color")) all]))
(define (opaque w) (struct-copy words w [pieces (for/list ([p (in-list (words-pieces w))]) (struct-copy piece p [color '(0 0 0 1)]))]))
(define (rest-of l) (if (pair? l) (cdr l) '()))
(define (trimmed pieces)        ; no space at the end, where it would move words that end or are centred at a place
  (define all (reverse pieces))
  (define text (string-trim (piece-text (car all)) #:left? #f))
  (define kept (if (string=? text "") (cdr all) (cons (struct-copy piece (car all) [text text]) (cdr all))))
  (if (string=? text "") (if (null? kept) '() (trimmed (reverse kept))) (reverse kept)))

;; Words that a program laid out as a web page does, for a box of a diagram: their lines, in the middle of it.
(define (web-words n style m a x y w h)
  (note! a "the exact layout of some words")
  (define lines '(()))
  (define (new-line!) (unless (null? (car lines)) (set! lines (cons '() lines))))
  (let walk ([n n] [style style] [a (deeper a n)])
    (for ([k (in-list (node-kids n))])
      (cond
        [(string? k)
         (define t (regexp-replace* #px"\\s+" k " "))
         (define its (if (null? (car lines)) (string-trim t #:right? #f) t))
         (unless (string=? its "")
           (set! lines (cons (cons (piece-of its style (or (style-color style 'color) '(0 0 0 1)) 0.0 0.0) (car lines)) (cdr lines))))]
        [(node-name k)
         (spend! a)
         (define name (string-replace (node-name k) "other:" ""))
         (define look (let ([s (style-of k style (around-rules a) (around-within a))]) (if (member name '("b" "strong")) (hash-set s 'font-weight "bold") s)))
         (cond
           [(or (equal? (style-ref look 'display) "none") (member name '("script" "style"))) (void)]
           [(string=? name "br") (set! lines (cons '() lines))]
           [else
            (define block? (member name '("div" "p" "li" "ul" "ol" "h1" "h2" "h3" "h4" "tr" "table" "body")))
            (when block? (new-line!))
            (walk k look (deeper a k))
            (when block? (new-line!))])])))
  (define-values (left top wide high across down wraps?) (web-place n style x y w h a))
  (define all
    (append* (for/list ([l (in-list (reverse lines))])
               (define its (if (pair? l) (trimmed (reverse l)) '()))
               (if (pair? its) (if (and wraps? (> wide 0)) (wrapped its wide) (list its)) '()))))
  (define heights (for/list ([l (in-list all)]) (* 1.2 (apply max (map piece-size l)))))
  (define-values (anchor from) (case across [(start) (values 'start left)] [(end) (values 'end (+ left wide))] [else (values 'middle (+ left (/ wide 2)))]))
  (for/fold ([out '()] [at (+ top (* (case down [(start) 0] [(end) 1] [else 1/2]) (- high (apply + heights))))] #:result (reverse out)) ([l (in-list all)] [its (in-list heights)])
    (values (cons (words m (->fl from) (->fl (+ at (* 0.78 its))) anchor (and (> wide 0) (->fl (* 1.15 wide))) l) out) (+ at its))))

;; Where the words of a web page's box are: -> its left, top, width and height, how they stand in it, and whether they go on below at its end. Programs say it
;; in the box's own size, or, as draw.io does for a box as large as the drawing, in the margins and the width of what is in it.
(define (web-place n style x y w h a)
  (define inner
    (let dig ([n n] [depth 0])
      (define k (findf (lambda (k) (node-name k)) (node-elements n)))
      (if (and k (< depth 4)) (cons (let-values ([(says must) (read-declarations (node-attr k 'style ""))]) (append must says)) (dig k (add1 depth))) '())))
  (define (said key) (for/or ([says (in-list inner)]) (let ([v (assq key says)]) (and v (cdr v)))))
  (define (long key) (let ([v (said key)]) (and v (length-in v))))
  (define across
    (match (or (said 'justify-content) "")
      [(regexp #rx"center") 'middle] [(regexp #rx"flex-end|right") 'end] [(regexp #rx"flex-start|left") 'start]
      [_ (match (or (said 'text-align) "") [(regexp #rx"left|start|justify") 'start] [(regexp #rx"right|end") 'end] [_ 'middle])]))
  (define down (match (or (said 'align-items) (said 'vertical-align) "") [(regexp #rx"flex-start") 'start] [(regexp #rx"flex-end") 'end] [_ 'middle]))
  (define wraps? (not (regexp-match? #rx"nowrap" (or (for/last ([says (in-list inner)] #:when (assq 'white-space says)) (cdr (assq 'white-space says))) (style-ref style 'white-space "")))))
  (define flex? (regexp-match? #rx"flex" (or (said 'display) "")))
  (define margin (or (long 'margin-left) 0.0))
  (define padding (or (long 'padding-top) 0.0))
  (define wide (long 'width))
  (if (and flex? wide (long 'height) (said 'padding-top))
      (values (+ x margin) (+ y padding) wide (long 'height) across down (and wraps? (> wide 2)))
      (values x y w h across down wraps?)))

;; Lines that are about as wide as the box, since how wide letters are is not known here.
(define (wrapped ps wide)
  (define parts (append* (for/list ([p (in-list ps)]) (for/list ([w (in-list (regexp-match* #px"\\S+\\s*|\\s+" (piece-text p)))]) (struct-copy piece p [text (string->immutable-string w)])))))
  (define-values (lines last _long)
    (for/fold ([lines '()] [now '()] [long 0.0]) ([p (in-list parts)])
      (define its (pieces-width (list p)))
      (if (and (pair? now) (> (+ long its) (* 1.02 wide)))
          (values (cons now lines) (list p) its)
          (values lines (cons p now) (+ long its)))))
  (filter pair? (for/list ([l (in-list (reverse (cons last lines)))]) (if (null? l) '() (trimmed (joined (reverse l)))))))
(define (joined ps)      ; words that look the same are one piece again
  (reverse (for/fold ([out '()]) ([p (in-list ps)])
             (if (and (pair? out) (equal? (struct-copy piece p [text ""]) (struct-copy piece (car out) [text ""])))
                 (cons (struct-copy piece p [text (string->immutable-string (string-append (piece-text (car out)) (piece-text p)))]) (cdr out))
                 (cons p out)))))
