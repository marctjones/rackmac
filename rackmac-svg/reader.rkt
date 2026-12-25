#lang racket/base
;; An SVG file as what is drawn of it (docs/SVG.md). Nothing in the file is run, and nothing outside it is looked at: a link leads to an id in the same file or
;; to a picture inside it. The work is bounded by how many elements are drawn, each use of one again counted, and by how many steps that makes.
(require racket/contract/base racket/list racket/match racket/string net/base64
         "css.rkt" "drawing.rkt" "outline.rkt" "steps.rkt" "style.rkt" "tree.rkt" "values.rkt")
(provide (contract-out [read-svg (-> bytes? drawing?)]))      ; exn:fail:user says why it cannot be shown

(define most-elements 200000)
(define most-steps 1500000)
(define most-deep 200)
(define most-side 20000)

;; ids: id -> node. wide, high: of what a percentage is. near: how far a curve may be from its place. chain: the ids that are being drawn, so that
;; none is drawn inside itself. within: the elements round, as css.rkt has them. left, steps: boxes, what may still be drawn. missing: a mutable set.
;; pictures: a mutable table, node -> the bytes in it, so that one that is used again is read once.
(struct around (ids rules wide high near chain within left steps missing pictures))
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
(define (deeper a n) (struct-copy around a [within (cons (element-key n) (around-within a))]))

(define (read-svg bytes)
  (define root
    (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:user? e)))) (lambda (_) (raise-user-error "This drawing cannot be shown. The file is damaged."))])
      (read-tree bytes)))
  (define ids (make-hash))
  (define css (open-output-string))
  (define missing (make-hash))
  (define title (let ([t (findf (lambda (k) (equal? (node-name k) "title")) (node-elements root))]) (and t (string->immutable-string (string-normalize-spaces (node-text t))))))
  (let look ([n root])
    (define id (node-attr n 'id))
    (when (and id (not (hash-has-key? ids id))) (hash-set! ids id n))
    (when (member (node-name n) '("style" "other:style")) (write-string (node-text n) css) (newline css))
    (for ([k (in-list (node-elements n))]) (look k)))
  (define view (view-of root))
  (define (side name whole) (let ([s (node-attr root name)]) (and s (not (regexp-match? #rx"%" s)) (let ([v (length-in s)]) (and v (positive? v) v)))))
  (define-values (asked-wide asked-high) (values (side 'width 0) (side 'height 0)))
  (define-values (wide high)
    (cond [(and asked-wide asked-high) (values asked-wide asked-high)]
          [view (define-values (w h) (values (third view) (fourth view)))
                (cond [asked-wide (values asked-wide (* asked-wide (/ h w)))] [asked-high (values (* asked-high (/ w h)) asked-high)] [else (values w h)])]
          [else (values (or asked-wide 300.0) (or asked-high 150.0))]))
  (define k (min 1.0 (/ most-side (max wide high))))
  (define-values (w h) (values (max 1e-3 (* k wide)) (max 1e-3 (* k high))))
  (define fit (matrix-times (scaling k k) (if view (view-matrix view 0.0 0.0 wide high (node-attr root 'preserveAspectRatio "")) unmoved)))
  (define a (around ids (read-rules (get-output-string css)) (if view (third view) wide) (if view (fourth view) high) (/ (max w h) 20000) '() '() (box most-elements) (box 0) missing (make-hasheq)))
  (define style (style-of root first-style (around-rules a) '()))
  (define ops (inside root style fit a))
  (define counted (unbox (around-steps a)))
  (drawing w h (and title (not (string=? title "")) title) (if (= (style-part style 'opacity) 1.0) ops (list (group (style-part style 'opacity) #f #f #f ops)))
           (sort (hash-keys missing) string<?) counted))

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
       [(equal? (style-ref style 'display) "none") '()]
       [else
        (define here (matrix-times m (transform-in (style-ref style 'transform))))
        (define ops (drawn n name style here a))
        (if (null? ops) '() (as-one n style here a ops))])]))

(define (drawn n name style m a)
  (define shows? (not (member (style-ref style 'visibility "visible") '("hidden" "collapse"))))
  (define (across key [usual 0.0]) (or (length-in (node-attr n key) #:whole (around-wide a) #:em (style-size style)) usual))
  (define (down key [usual 0.0]) (or (length-in (node-attr n key) #:whole (around-high a) #:em (style-size style)) usual))
  (define (length key) (or (length-in (node-attr n key) #:whole (/ (sqrt (+ (* (around-wide a) (around-wide a)) (* (around-high a) (around-high a)))) (sqrt 2.0)) #:em (style-size style)) 0.0))
  (define (shape steps #:arrows? [arrows? #f]) (if (and shows? (pair? steps)) (shape-ops steps style m a arrows?) '()))
  (case name
    [("g" "a") (inside n style m a)]
    [("switch")
     ;; the first that can be shown; words in a web page's layout only when nothing else is there
     (define its (deeper a n))
     (define ks (filter (lambda (k) (and (node-name k) (not (node-attr k 'requiredExtensions)) (regexp-match? #px"^\\s*$|(?i:\\ben)" (node-attr k 'systemLanguage "")))) (node-elements n)))
     (define chosen (or (findf (lambda (k) (not (equal? (node-name k) "foreignObject"))) ks) (and (pair? ks) (car ks))))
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
        (cond
          [(member (node-name target) '("symbol" "svg"))
           (spend! a)
           (define its-style (style-of target style (around-rules a) (around-within its)))
           (define (side key whole) (or (length-in (node-attr n key) #:whole whole) (length-in (node-attr target key) #:whole whole) whole))
           (viewport n target its-style at its 0.0 0.0 (side 'width (around-wide a)) (side 'height (around-high a)))]
          [else (draw target style at its)])])]
    [("path") (shape (let ([d (node-attr n 'd "")]) (path-in d)) #:arrows? #t)]
    [("rect")
     (define-values (w h) (values (across 'width) (down 'height)))
     (define-values (rx ry) (let ([rx (node-attr n 'rx)] [ry (node-attr n 'ry)]) (values (if (length-in rx) (across 'rx) (down 'ry)) (if (length-in ry) (down 'ry) (across 'rx)))))
     (if (and (> w 0) (> h 0)) (shape (box-steps (across 'x) (down 'y) w h (max 0.0 rx) (max 0.0 ry))) '())]
    [("circle") (let ([r (length 'r)]) (if (> r 0) (shape (oval-steps (across 'cx) (down 'cy) r r)) '()))]
    [("ellipse") (let ([rx (across 'rx (down 'ry))] [ry (down 'ry (across 'rx))]) (if (and (> rx 0) (> ry 0)) (shape (oval-steps (across 'cx) (down 'cy) rx ry)) '()))]
    [("line") (shape (points-steps (list (across 'x1) (down 'y1) (across 'x2) (down 'y2)) #f) #:arrows? #t)]
    [("polyline") (shape (points-steps (numbers-in (node-attr n 'points "")) #f) #:arrows? #t)]
    [("polygon") (shape (points-steps (numbers-in (node-attr n 'points "")) #t) #:arrows? #t)]
    [("image") (if shows? (picture-ops n m a (across 'x) (down 'y) (across 'width) (down 'height)) '())]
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
  (when (and (style-ref style 'filter) (not (equal? (style-ref style 'filter) "none"))) (note! a "shadows and other effects"))
  (when (not (member (style-ref style 'mix-blend-mode "normal") '("normal"))) (note! a "mixing with the colors behind"))
  (define cut (let ([c (style-ref style 'clip-path)]) (if (and c (not (string=? c "none"))) (clip-with c ops m a) ops)))
  (define masked (let ([v (style-ref style 'mask)]) (if (and v (url-id v)) (mask-with (url-id v) cut m a) cut)))
  (define opacity (style-part style 'opacity))
  (cond [(= opacity 1.0) masked]
        [(= opacity 0.0) '()]
        [(match masked [(list (fill (? list? c) steps)) (list (fill (fainter c opacity) steps))] [_ #f])]
        [else (count! a 200) (list (group opacity #f #f #f masked))]))
(define (fainter c opacity) (list (first c) (second c) (third c) (* opacity (fourth c))))

(define (clip-with words ops m a)
  (define id (url-id words))
  (define n (and id (hash-ref (around-ids a) id #f)))
  (cond
    [(not id) (note! a "a shape that something is cut to") ops]
    [(or (not n) (not (equal? (node-name n) "clipPath")) (member id (around-chain a))) ops]
    [(null? ops) '()]
    [else
     (define its (struct-copy around a [chain (cons id (around-chain a))]))
     (define style (style-of n first-style (around-rules a) (around-within a)))
     (define at (matrix-times (units n 'clipPathUnits "userSpaceOnUse" ops m) (transform-in (style-ref style 'transform))))
     (define cover (clip-shapes (inside n (hash-set style 'as-clip "yes") at its)))
     (count! a 1000)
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
     (define style (style-of n first-style (around-rules a) (around-within a)))
     (define cover (inside n style (units n 'maskContentUnits "userSpaceOnUse" ops m) its))
     (count! a 1000)
     (if (null? cover) '() (list (group 1 #f cover (not (regexp-match? #rx"alpha" (node-attr n 'mask-type (node-attr n 'style "")))) ops)))]))
;; The matrix for what is said in parts of the box round what is drawn, where n says that it is.
(define (units n key usual ops m)
  (cond
    [(string=? (node-attr n key usual) "objectBoundingBox")
     ;; the box is that of the drawing's units, which is the same but for what is turned
     (define b (ops-box ops))
     (if b (matrix-times (shift (first b) (second b)) (scaling (- (third b) (first b)) (- (fourth b) (second b)))) m)]
    [else m]))
(define (ops-box ops)
  (define boxes
    (filter values
            (for/list ([o (in-list ops)])
              (match o
                [(fill _ steps) (steps-box steps)]
                [(photo m (list l t r b) _ _) (steps-box (moved-steps m (box-steps l t (- r l) (- b t))))]
                [(group _ _ _ _ ops) (ops-box ops)]
                [_ #f]))))
  (and (pair? boxes) (list (apply min (map first boxes)) (apply min (map second boxes)) (apply max (map third boxes)) (apply max (map fourth boxes)))))

;; ---- shapes -----------------------------------------------------------------------------------------

(define most-reach 1e8)
(define (kept a steps)       ; counted, and nothing that is out of all bounds
  (count! a (length steps))
  (if (for*/and ([s (in-list steps)] [v (in-list (cdr s))]) (< (- most-reach) v most-reach)) steps '()))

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
       (define width (or (length-in (style-ref style 'stroke-width "1") #:whole (around-wide a) #:em (style-size style)) 1.0))
       (define its (if (equal? (style-ref style 'vector-effect) "non-scaling-stroke") (/ width (max grow 1e-9)) width))
       (define dashes (let ([d (style-ref style 'stroke-dasharray "none")]) (if (regexp-match? #rx"none" d) '() (map abs (numbers-in d)))))
       (if (> its 0)
           (painted 'stroke 'stroke-opacity
                    (stroke-steps steps its #:near near #:dashes dashes #:offset (or (length-in (style-ref style 'stroke-dashoffset)) 0.0)
                                  #:cap (match (style-ref style 'stroke-linecap) ["round" 'round] ["square" 'square] [_ 'butt])
                                  #:join (match (style-ref style 'stroke-linejoin) ["round" 'round] ["bevel" 'bevel] [_ 'miter])
                                  #:limit (or (number-in (style-ref style 'stroke-miterlimit)) 4)))
           '())]))
  (append inside-of line (if (and arrows? (not clip?)) (arrow-ops steps style m a) '())))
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
         [words (or (number-in (string-trim words "deg")) 0.0)]))
     (define width (if (equal? (node-attr n 'markerUnits) "userSpaceOnUse") 1.0 (or (length-in (style-ref style 'stroke-width "1")) 1.0)))
     (define-values (w h) (values (or (length-in (node-attr n 'markerWidth)) 3.0) (or (length-in (node-attr n 'markerHeight)) 3.0)))
     (define view (view-of n))
     (define fit (if view (view-matrix view 0.0 0.0 w h (node-attr n 'preserveAspectRatio "")) unmoved))
     (define (ref key) (match (node-attr n key "0") [(or "left" "top") 0.0] ["center" (/ (if view (list-ref view (if (eq? key 'refX) 2 3)) w) 2)] [v (or (length-in v) 0.0)]))
     (define-values (rx ry) (matrix-at fit (ref 'refX) (ref 'refY)))
     (define its (struct-copy around a [chain (cons id (around-chain a))]))
     (define look (style-of n first-style (around-rules a) (around-within a)))
     (define with-context (hash-set* look 'context-stroke (solid style 'stroke) 'context-fill (solid style 'fill)))
     (define at (matrix-times m (matrix-times (shift x y) (matrix-times (turning angle) (scaling width width)))))
     (inside n with-context (matrix-times at (matrix-times (shift (- rx) (- ry)) fit)) its)]))
(define (solid style key) (let ([v (style-ref style key "none")]) (if (string-ci=? v "currentcolor") (style-ref style 'color "black") v)))

;; ---- paint ------------------------------------------------------------------------------------------

;; words: what the file says to fill with. steps: in the drawing's units. its-box: gives the box round the shape in its own.
(define (paint-ops words style key opacity its-box steps m a)
  (define (plain c) (if (and c (> (* opacity (fourth c)) 0)) (list (fill (fainter c opacity) steps)) '()))
  (match words
    [(regexp #rx"^context-(fill|stroke)$" (list whole _)) (let ([w (style-ref style (string->symbol whole) "none")]) (if (regexp-match? #rx"^context-|^none$" w) '() (paint-ops w style key opacity its-box steps m a)))]
    [(regexp #rx"^ *url")
     (define id (url-id words))
     (define n (and id (hash-ref (around-ids a) id #f)))
     (define instead (let ([w (regexp-match #px"\\)\\s*(\\S.*)$" words)]) (and w (color-in (second w)))))
     (case (and n (node-name n))
       [("linearGradient" "radialGradient")
        (define paint (gradient-of n opacity its-box m a))
        (when (radial? paint) (count! a 1000))       ; which is worked out for each pixel
        (if paint (list (fill paint steps)) '())]
       [("pattern") (pattern-ops n opacity its-box steps m a)]
       [else (plain instead)])]
    [_ (plain (style-color style key))]))

;; What an element has itself, or the one that it says it is like.
(define (chain-of n a)
  (let loop ([n n] [out '()])
    (define next (let ([id (local-id n)]) (and id (hash-ref (around-ids a) id #f))))
    (define all (cons n out))
    (if (and next (not (memq next all)) (< (length all) 20)) (loop next all) (reverse all))))
(define (from-chain ns key [usual #f]) (or (for/or ([n (in-list ns)]) (node-attr n key)) usual))

(define (gradient-of n opacity its-box m a)
  (define ns (chain-of n a))
  (define stops
    (let ([with (findf (lambda (n) (for/or ([k (in-list (node-elements n))]) (equal? (node-name k) "stop"))) ns)])
      (define-values (out _last)
        (for/fold ([out '()] [last 0.0]) ([k (in-list (if with (node-elements with) '()))] #:when (equal? (node-name k) "stop"))
          (define style (style-of k first-style (around-rules a) '()))
          (define c (or (style-color style 'stop-color) '(0 0 0 1)))
          (define at (max last (part-in (node-attr k 'offset) 0)))
          (values (cons (cons at (fainter c (* opacity (style-part style 'stop-opacity)))) out) at)))
      (reverse out)))
  (define boxed? (not (equal? (from-chain ns 'gradientUnits) "userSpaceOnUse")))
  (define box (and boxed? (its-box)))
  (define (at key usual whole) (or (length-in (from-chain ns key) #:whole (if boxed? 1.0 whole)) (* usual (if boxed? 1.0 whole))))
  (define spread (match (from-chain ns 'spreadMethod) ["repeat" 'repeat] ["reflect" 'reflect] [_ 'pad]))
  (define to-shape (matrix-times (if box (matrix-times (shift (first box) (second box)) (scaling (- (third box) (first box)) (- (fourth box) (second box)))) unmoved)
                                 (transform-in (from-chain ns 'gradientTransform))))
  (define back (matrix-inverse (matrix-times m to-shape)))
  (define last-color (and (pair? stops) (cdr (last stops))))
  (cond
    [(null? stops) #f]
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
     (if (<= r 1e-9) last-color (radial back cx cy r fx fy stops spread))]))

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
  (define turned (transform-in (from-chain ns 'patternTransform)))
  (define back (matrix-inverse turned))
  (cond
    [(or (not source) (not back) (<= w 1e-6) (<= h 1e-6) (member id (around-chain a))) '()]
    [else
     (define its (struct-copy around a [chain (cons id (around-chain a))]))
     (define covered (steps-box (moved-steps back (box-steps (first box) (second box) bw bh))))
     (define-values (i0 j0 i1 j1)
       (values (floor (/ (- (first covered) x) w)) (floor (/ (- (second covered) y) h)) (ceiling (/ (- (third covered) x) w)) (ceiling (/ (- (fourth covered) y) h))))
     (define view (match (numbers-in (from-chain ns 'viewBox "")) [(list a b c d) #:when (and (> c 0) (> d 0)) (list a b c d)] [_ #f]))
     (cond
       [(> (* (- i1 i0) (- j1 j0)) most-tiles) (note! a "a very fine pattern") '()]
       [else
        (define style (style-of source first-style (around-rules a) '()))
        (define ops
          (append*
           (for*/list ([j (in-range j0 j1)] [i (in-range i0 i1)])
             (define-values (tx ty) (values (+ x (* i w)) (+ y (* j h))))
             (define tile (matrix-times m turned))
             (define inner
               (cond [view (view-matrix view tx ty w h (from-chain ns 'preserveAspectRatio ""))]
                     [(equal? (from-chain ns 'patternContentUnits) "objectBoundingBox") (matrix-times (shift (+ tx (- (first box) x)) (+ ty (- (second box) y))) (scaling bw bh))]
                     [else (shift (* i w) (* j h))]))
             (define its-ops (inside source style (matrix-times tile inner) its))
             (if (or (null? its-ops) (= 1 (* (- i1 i0) (- j1 j0)))) its-ops (list (clipped (moved-steps tile (box-steps tx ty w h)) its-ops))))))
        (define cut (if (null? ops) '() (list (clipped steps ops))))
        (if (or (null? cut) (= opacity 1.0)) cut (list (group opacity #f #f #f cut)))])]))

;; ---- pictures ---------------------------------------------------------------------------------------

(define (picture-ops n m a x y w h)
  (define href (node-attr n 'href ""))
  (match (regexp-match #px"^\\s*data:([^;,]*)([^,]*)," (substring href 0 (min 200 (string-length href))))
    [#f (note! a "pictures from outside the file") '()]
    [(list start type how)
     (cond
       [(regexp-match? #rx"svg" type) (note! a "drawings inside the drawing") '()]
       [(not (regexp-match? #rx"base64" how)) '()]
       [else
        (count! a 500)
        (define bytes (hash-ref! (around-pictures a) n (lambda () (base64-decode (string->bytes/latin-1 (substring href (string-length start)) 63)))))
        (define-values (across down whole?) (place-in (node-attr n 'preserveAspectRatio "")))
        ;; without a size, that of the picture, which is known when it is drawn
        (list (photo m (list x y (+ x (max 0.0 w)) (+ y (max 0.0 h))) (if across (list across down whole?) 'fill) bytes))])]))

;; ---- words ------------------------------------------------------------------------------------------

(define (families-of style)
  (for*/list ([f (in-list (string-split (style-ref style 'font-family "") ","))] [name (in-value (string-trim (string-trim f) #px"[\"' ]+"))] #:unless (string=? name "")) (string->immutable-string name)))
(define (weight-of style)
  (match (style-ref style 'font-weight "normal") ["normal" 400] ["bold" 700] ["bolder" 700] ["lighter" 300] [w (let ([n (number-in w)]) (if n (max 1 (min 1000 (inexact->exact (round n)))) 400))]))
(define (piece-of text style color dx dy)
  (piece (string->immutable-string text) (families-of style) (style-size style) (weight-of style) (and (member (style-ref style 'font-style "normal") '("italic" "oblique")) #t)
         (regexp-match? #rx"underline" (style-ref style 'text-decoration "")) color dx dy))
(define (words-color style a)
  (define opacity (style-part style 'fill-opacity))
  (cond
    [(style-ref style 'as-clip) '(0 0 0 1)]
    [(not (paints? style 'fill)) (let ([c (and (paints? style 'stroke) (style-color style 'stroke))]) (and c (begin (note! a "words with only an outline") c)))]
    [(url-id (style-ref style 'fill))
     => (lambda (id)
          (define n (hash-ref (around-ids a) id #f))
          (define g (and n (member (node-name n) '("linearGradient" "radialGradient")) (gradient-of n opacity (lambda () '(0.0 0.0 1.0 1.0)) unmoved a)))
          (note! a "words in more than one color")
          (cond [(linear? g) (cdr (first (linear-stops g)))] [(radial? g) (cdr (first (radial-stops g)))] [g g] [else '(0 0 0 1)]))]
    [else (let ([c (style-color style 'fill)]) (and c (fainter c opacity)))]))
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
    (define color (and (not (equal? (style-ref style 'visibility) "hidden")) (words-color style a)))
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
        [(equal? (node-name k) "textPath") (note! a "words along a curve")])))
  (walk n style a)
  (finish!)
  (for*/list ([l (in-list (reverse lines))] [its (in-value (trimmed (reverse (cdr l))))] #:when (pair? its))
    (match-define (list x y anchor fit) (car l))
    (count! a 20)
    (words m x y anchor fit its)))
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
  (define all (filter values (for/list ([l (in-list (reverse lines))]) (and (pair? l) (let ([t (trimmed (reverse l))]) (and (pair? t) t))))))
  (define heights (for/list ([l (in-list all)]) (* 1.3 (apply max (map piece-size l)))))
  (for/fold ([out '()] [top (+ y (/ (- h (apply + heights)) 2))] #:result (reverse out)) ([l (in-list all)] [high (in-list heights)])
    (values (cons (words m (+ x (/ w 2)) (+ top (* 0.74 high)) 'middle (and (> w 0) w) l) out) (+ top high))))
