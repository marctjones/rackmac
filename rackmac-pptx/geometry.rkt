#lang racket/base
;; The outlines of shapes, in points from the top left of the shape's box: PowerPoint's own shapes by their names (ECMA-376, part 1, 20.1.10.56) and
;; those that a file draws itself. An outline is a list of steps, (move x y), (line x y), (curve x1 y1 x2 y2 x y) and (close), as Rally draws them.
(require racket/contract/base racket/list racket/math racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "../rackmac-slides/outline.rkt" "../rackmac-docx/drawing-colors.rkt")
(define length/c (>=/c 0))
(provide
 (contract-out
  ;; name, width, height, and what moves its corners: a hash from the name of an adjustment to a number. text: where its words go, as
  ;; (list x y w h). open?: only lines, which nothing fills. known?: #f when it is a shape that is shown as its box.
  [struct outline ([steps list?] [text (list/c real? real? real? real?)] [open? boolean?] [known? boolean?])]
  [preset-outline (-> string? length/c length/c hash? outline?)]
  [custom-outline (-> x? length/c length/c outline?)]         ; of a custGeom
  [adjustments (-> (or/c #f x?) hash?)]                       ; of an avLst
  ;; Turned clockwise by so many degrees about the middle of a box, after it was mirrored.
  ;; Curves along an ellipse with this middle and these radii, from an angle on by so many degrees, clockwise. It starts where the pen is.
  [arc (-> real? real? real? real? real? real? list?)]
  [turned-steps (-> list? length/c length/c real? boolean? boolean? list?)]
  ;; Where something is: its box before it is turned, and how it is turned and mirrored.
  [struct place ([x real?] [y real?] [w real?] [h real?] [degrees real?] [flip-h? any/c] [flip-v? any/c])]
  ;; What a group does to the places in it, which are in a box of its own with this corner and size: they are scaled into its place, then mirrored and turned with it.
  [in-group (-> place? real? real? real? real? (-> place? place?))]
  ;; Where the words of a shape are, as (list x y w h) from the top left of its box, and how far they are turned round the middle of that; #f when they stand level.
  ;; Given: the shape's width and height, the room in it before anything is turned, how far that goes round with the shape, how far the words are turned with it, and
  ;; how far they are turned in it.
  [turned-room (-> length/c length/c (list/c real? real? real? real?) real? real? (or/c 0 90 180 270) (values (list/c real? real? real? real?) (or/c #f real?)))]))

(struct outline (steps text open? known?))

(define (adjustments e)
  (for*/hash ([g (in-list (named e "gd"))] [m (in-value (regexp-match #px"^val (-?[0-9]{1,12})$" (x-attr g 'fmla "")))] #:when m)
    (values (x-attr g 'name "") (string->number (cadr m)))))

;; ---- pieces -----------------------------------------------------------------------------------------

(define (polygon . points)
  (append (list (list* 'move (car points))) (for/list ([p (in-list (cdr points))]) (list* 'line p)) '((close))))
(define (polyline . points) (cons (list* 'move (car points)) (for/list ([p (in-list (cdr points))]) (list* 'line p))))
;; Curves along an ellipse with this middle and these radii, from an angle on by so many degrees, clockwise. It starts where the pen is.
(define (arc cx cy rx ry from sweep)
  (define pieces (max 1 (inexact->exact (ceiling (/ (abs sweep) 90)))))
  (define step (degrees->radians (/ sweep pieces)))
  (define k (* 4/3 (tan (/ step 4))))
  (for/list ([i (in-range pieces)])
    (define a (+ (degrees->radians from) (* i step)))
    (define b (+ a step))
    (define-values (ca sa cb sb) (values (cos a) (sin a) (cos b) (sin b)))
    (list 'curve (+ cx (* rx (- ca (* k sa)))) (+ cy (* ry (+ sa (* k ca)))) (+ cx (* rx (+ cb (* k sb)))) (+ cy (* ry (- sb (* k cb))))
          (+ cx (* rx cb)) (+ cy (* ry sb)))))
(define (on-ellipse cx cy rx ry angle) (let ([a (degrees->radians angle)]) (list (+ cx (* rx (cos a))) (+ cy (* ry (sin a))))))
(define (ellipse cx cy rx ry [sweep 360]) (append (list (list 'move (+ cx rx) cy)) (arc cx cy rx ry 0 sweep) '((close))))
;; A box whose corners, from the top left on clockwise, are each cut or rounded by so much.
(define (cornered w h kind tl tr br bl)
  (define (corner r cx cy from to-x to-y)
    (cond [(zero? r) '()] [(eq? kind 'round) (arc cx cy r r from 90)] [else (list (list 'line to-x to-y))]))
  (append (list (list 'move tl 0) (list 'line (- w tr) 0)) (corner tr (- w tr) tr -90 w tr)
          (list (list 'line w (- h br))) (corner br (- w br) (- h br) 0 (- w br) h)
          (list (list 'line bl h)) (corner bl bl (- h bl) 90 0 (- h bl))
          (list (list 'line 0 tl)) (corner tl tl tl 180 tl 0) '((close))))
;; Corners on an ellipse in the box, the first at the top; with inner, every second one so far in.
(define (star w h corners [inner #f])
  (define n (if inner (* 2 corners) corners))
  (define-values (cx cy) (values (/ w 2) (/ h 2)))
  (apply polygon (for/list ([i (in-range n)])
                   (define part (if (and inner (odd? i)) inner 1))
                   (on-ellipse cx cy (* cx part) (* cy part) (- (/ (* 360 i) n) 90)))))

;; ---- by name ----------------------------------------------------------------------------------------

(define (preset-outline name w h moved)
  (define side (min w h))
  (define full (list 0 0 w h))
  ;; An adjustment as a part of one, no smaller than 0 and no larger than most.
  (define (part key usual [most 1]) (max 0 (min most (/ (hash-ref moved key usual) 100000.0))))
  (define (free key usual) (max -20.0 (min 20.0 (/ (hash-ref moved key usual) 100000.0))))
  (define (angle key usual) (/ (hash-ref moved key usual) 60000.0))
  (define (shape steps [text full]) (outline steps text #f #t))
  (define (lines steps) (outline steps full #t #t))
  (define (inside dx [dy dx]) (list dx dy (max 0 (- w (* 2 dx))) (max 0 (- h (* 2 dy)))))
  (define oval-text (inside (* 0.1464 w) (* 0.1464 h)))
  (define (rounded kind tl tr br bl)
    (define most (/ side 2))
    (define (cut p) (min most (* side p)))
    (shape (cornered w h kind (cut tl) (cut tr) (cut br) (cut bl)) (inside (* 0.29 (cut (max tl tr br bl))))))
  (define (round r) (rounded 'round r r r r))
  (define box (polygon (list 0 0) (list w 0) (list w h) (list 0 h)))
  ;; An arrow to the right in a box of a by b, then laid the way it goes. thick and long: of its shaft and its head.
  (define (arrow a b both?)
    (define thick (part "adj1" 50000))
    (define head (min (* (min a b) (part "adj2" 50000 100)) (if both? (/ a 2) a)))
    (define-values (top bottom) (values (* b (/ (- 1 thick) 2)) (* b (/ (+ 1 thick) 2))))
    (define tip (list (list (- a head) top) (list (- a head) 0) (list a (/ b 2)) (list (- a head) b) (list (- a head) bottom)))
    (apply polygon (append (if both? (list (list head bottom) (list head b) (list 0 (/ b 2)) (list head 0) (list head top)) (list (list 0 bottom) (list 0 top))) tip)))
  (define (laid steps f) (for/list ([s (in-list steps)]) (map-step s f)))
  ;; A balloon: its outline, drawn out to the point that adj1 and adj2 say from the middle.
  (define (balloon steps text)
    (define-values (cx cy) (values (/ w 2) (/ h 2)))
    (define-values (dx dy) (values (* w (free "adj1" -20833)) (* h (free "adj2" 62500))))
    (define way (if (and (zero? dx) (zero? dy)) 0 (atan dy dx)))
    ;; how far round from the way to the tip, from minus half a turn to half of one
    (define (off p)
      (define-values (x y) (values (- (car p) cx) (- (cdr p) cy)))
      (define d (- (if (and (zero? x) (zero? y)) 0 (atan y x)) way))
      (cond [(> d pi) (- d (* 2 pi))] [(<= d (- pi)) (+ d (* 2 pi))] [else d]))
    (define edge (dense (cdr (car (flatten-steps steps)))))
    ;; round from the tip, clockwise, but for what the tip takes the place of
    (define kept (sort (filter (lambda (p) (> (abs (off p)) 0.16)) edge) < #:key (lambda (p) (let ([d (off p)]) (if (negative? d) (+ d (* 2 pi)) d)))))
    (outline (apply polygon (list (+ cx dx) (+ cy dy)) (for/list ([p (in-list kept)]) (list (car p) (cdr p)))) text #f #t))
  (define (connector . points) (lines (apply polyline points)))
  (case name
    [("rect" "flowChartProcess" "actionButtonBlank" "textNoShape") (shape box)]
    [("roundRect" "flowChartAlternateProcess") (round (part "adj" 16667 1/2))]
    [("flowChartTerminator") (round 1/2)]
    [("round1Rect") (rounded 'round 0 (part "adj" 16667 1/2) 0 0)]
    [("round2SameRect") (let ([a (part "adj1" 16667 1/2)] [b (part "adj2" 0 1/2)]) (rounded 'round a a b b))]
    [("round2DiagRect") (let ([a (part "adj1" 16667 1/2)] [b (part "adj2" 0 1/2)]) (rounded 'round a b a b))]
    [("snip1Rect") (rounded 'cut 0 (part "adj" 16667 1/2) 0 0)]
    [("snip2SameRect") (let ([a (part "adj1" 16667 1/2)] [b (part "adj2" 0 1/2)]) (rounded 'cut a a b b))]
    [("snip2DiagRect") (let ([a (part "adj1" 0 1/2)] [b (part "adj2" 16667 1/2)]) (rounded 'cut a b a b))]
    [("octagon") (let ([a (part "adj" 29289 1/2)]) (rounded 'cut a a a a))]
    [("plaque") (round (part "adj" 16667 1/2))]
    [("foldedCorner") (rounded 'cut 0 0 (part "adj" 16667 1/2) 0)]
    [("ellipse" "flowChartConnector") (shape (ellipse (/ w 2) (/ h 2) (/ w 2) (/ h 2)) oval-text)]
    [("triangle" "flowChartExtract")
     (define at (* w (part "adj" 50000)))
     (shape (polygon (list at 0) (list w h) (list 0 h)) (list (/ at 2) (/ h 2) (/ w 2) (/ h 2)))]
    [("flowChartMerge") (shape (polygon (list 0 0) (list w 0) (list (/ w 2) h)) (list (/ w 4) 0 (/ w 2) (/ h 2)))]
    [("rtTriangle") (shape (polygon (list 0 0) (list w h) (list 0 h)) (list (/ w 12) (* 7/12 h) (/ w 2) (/ h 3)))]
    [("diamond" "flowChartDecision") (shape (polygon (list (/ w 2) 0) (list w (/ h 2)) (list (/ w 2) h) (list 0 (/ h 2))) (inside (/ w 4) (/ h 4)))]
    [("parallelogram" "flowChartInputOutput")
     (define by (if (string=? name "parallelogram") (min w (* side (part "adj" 25000 100))) (/ w 5)))
     (shape (polygon (list by 0) (list w 0) (list (- w by) h) (list 0 h)) (inside (/ by 2) 0))]
    [("trapezoid") (define by (min (/ w 2) (* side (part "adj" 25000 100)))) (shape (polygon (list by 0) (list (- w by) 0) (list w h) (list 0 h)) (inside (/ by 2) 0))]
    [("flowChartManualOperation") (shape (polygon (list 0 0) (list w 0) (list (* 4/5 w) h) (list (/ w 5) h)) (inside (/ w 5) 0))]
    [("flowChartManualInput") (shape (polygon (list 0 (/ h 5)) (list w 0) (list w h) (list 0 h)) (list 0 (/ h 5) w (* 4/5 h)))]
    [("hexagon" "flowChartPreparation")
     (define by (if (string=? name "hexagon") (min (/ w 2) (* side (part "adj" 25000 100))) (/ w 5)))
     (shape (polygon (list by 0) (list (- w by) 0) (list w (/ h 2)) (list (- w by) h) (list by h) (list 0 (/ h 2))) (inside (/ by 2) 0))]
    [("pentagon") (shape (star w h 5) (inside (* 0.18 w) (* 0.18 h)))]
    [("heptagon") (shape (star w h 7) oval-text)]
    [("decagon") (shape (star w h 10) oval-text)]
    [("dodecagon") (shape (star w h 12) oval-text)]
    [("star4") (shape (star w h 4 (* 2 (part "adj" 12500 1/2))) (inside (* 0.35 w) (* 0.35 h)))]
    [("star5") (shape (star w h 5 (* 2 (part "adj" 19098 1/2))) (inside (* 0.3 w) (* 0.35 h)))]
    [("star6") (shape (star w h 6 (* 2 (part "adj" 28868 1/2))) (inside (* 0.25 w) (* 0.25 h)))]
    [("star8" "star10" "star12" "star16" "star24" "star32")
     (shape (star w h (string->number (substring name 4)) (* 2 (part "adj" 37500 1/2))) oval-text)]
    [("irregularSeal1" "irregularSeal2") (shape (star w h 12 0.65) (inside (* 0.25 w) (* 0.25 h)))]
    [("homePlate" "flowChartOffpageConnector")
     (define by (min w (* side (part "adj" 50000 100))))
     (if (string=? name "homePlate")
         (shape (polygon (list 0 0) (list (- w by) 0) (list w (/ h 2)) (list (- w by) h) (list 0 h)) (list 0 0 (- w (/ by 2)) h))
         (shape (polygon (list 0 0) (list w 0) (list w (* 4/5 h)) (list (/ w 2) h) (list 0 (* 4/5 h))) (list 0 0 w (* 4/5 h))))]
    [("chevron")
     (define by (min w (* side (part "adj" 50000 100))))
     (shape (polygon (list 0 0) (list (- w by) 0) (list w (/ h 2)) (list (- w by) h) (list 0 h) (list by (/ h 2))) (if (< (* 2 by) w) (inside by 0) full))]
    [("rightArrow" "notchedRightArrow" "stripedRightArrow") (shape (arrow w h #f) (inside 0 (* h (/ (- 1 (part "adj1" 50000)) 2))))]
    [("leftArrow") (shape (laid (reverse-polygon (arrow w h #f)) (lambda (x y) (values (- w x) y))) (inside 0 (* h (/ (- 1 (part "adj1" 50000)) 2))))]
    [("leftRightArrow") (shape (arrow w h #t) (inside 0 (* h (/ (- 1 (part "adj1" 50000)) 2))))]
    [("downArrow") (shape (laid (reverse-polygon (arrow h w #f)) (lambda (x y) (values y x))) (inside (* w (/ (- 1 (part "adj1" 50000)) 2)) 0))]
    [("upArrow") (shape (laid (arrow h w #f) (lambda (x y) (values y (- h x)))) (inside (* w (/ (- 1 (part "adj1" 50000)) 2)) 0))]
    [("upDownArrow") (shape (laid (arrow h w #t) (lambda (x y) (values y (- h x)))) (inside (* w (/ (- 1 (part "adj1" 50000)) 2)) 0))]
    [("plus" "mathPlus")
     (define by (if (string=? name "plus") (* side (part "adj" 25000 1/2)) (* side 0.38)))
     (define-values (r b) (values (- w by) (- h by)))
     (shape (polygon (list by 0) (list r 0) (list r by) (list w by) (list w b) (list r b) (list r h) (list by h) (list by b) (list 0 b) (list 0 by) (list by by)))]
    [("mathMinus") (shape (polygon (list (* 0.13 w) (* 0.38 h)) (list (* 0.87 w) (* 0.38 h)) (list (* 0.87 w) (* 0.62 h)) (list (* 0.13 w) (* 0.62 h))))]
    [("corner" "halfFrame")
     (define-values (a b) (values (* side (part "adj1" (if (string=? name "corner") 50000 33333))) (* side (part "adj2" (if (string=? name "corner") 50000 33333)))))
     (if (string=? name "corner")
         (shape (polygon (list 0 0) (list b 0) (list b (- h a)) (list w (- h a)) (list w h) (list 0 h)))
         (shape (polygon (list 0 0) (list w 0) (list (max 0 (- w a)) a) (list b a) (list b (max 0 (- h b))) (list 0 h))))]
    [("frame" "bevel")
     (define by (* side (part "adj1" 12500 1/2)))
     (if (string=? name "bevel")
         (shape box (inside by))
         (shape (append box (polygon (list by by) (list by (- h by)) (list (- w by) (- h by)) (list (- w by) by))) (inside by)))]
    [("donut" "noSmoking")
     (define by (* side (part "adj" 25000 1/2)))
     (define-values (rx ry) (values (/ w 2) (/ h 2)))
     (shape (append (ellipse rx ry rx ry) (ellipse rx ry (max 0 (- rx by)) (max 0 (- ry by)) -360)) oval-text)]
    [("pie" "pieWedge" "chord" "arc" "blockArc" "teardrop")
     (define-values (rx ry) (values (/ w 2) (/ h 2)))
     (define-values (from to)
       (case name [("pie") (values (angle "adj1" 0) (angle "adj2" 16200000))] [("chord") (values (angle "adj1" 2700000) (angle "adj2" 16200000))]
         [("blockArc") (values (angle "adj1" 10800000) (angle "adj2" 0))] [("arc") (values (angle "adj1" 16200000) (angle "adj2" 0))] [else (values 0 270)]))
     (define sweep (let ([s (- to from)]) (if (<= s 0) (+ s 360) s)))
     (define start (cons 'move (on-ellipse rx ry rx ry from)))
     (define along (arc rx ry rx ry from sweep))
     (case name
       [("arc") (lines (cons start along))]
       [("chord") (shape (append (list start) along '((close))) oval-text)]
       [("pie") (shape (append (list (list 'move rx ry) (cons 'line (cdr start))) along '((close))) oval-text)]
       [("pieWedge") (shape (append (list (list 'move w h) (list 'line 0 h)) (arc w h w h 180 90) '((close))))]
       [("teardrop") (shape (append (list (list 'move w ry)) (arc rx ry rx ry 0 270) (list (list 'line w 0) '(close))) oval-text)]
       [else
        (define by (* side (part "adj3" 25000 1/2)))
        (define-values (ix iy) (values (max 0 (- rx by)) (max 0 (- ry by))))
        (shape (append (list start) along (list (cons 'line (on-ellipse rx ry ix iy (+ from sweep)))) (arc rx ry ix iy (+ from sweep) (- sweep)) '((close))))])]
    [("can" "flowChartMagneticDisk")
     (define ry (min (/ h 4) (* side (/ (part "adj" 25000 1) 2))))
     (define rx (/ w 2))
     (shape (append (list (list 'move 0 ry)) (arc rx ry rx ry 180 180) (list (list 'line w (- h ry))) (arc rx (- h ry) rx ry 0 180) '((close))) (list 0 (* 2 ry) w (max 0 (- h (* 3 ry)))))]
    [("flowChartDelay") (define rx (/ w 2)) (shape (append (list (list 'move 0 0) (list 'line rx 0)) (arc rx (/ h 2) rx (/ h 2) -90 180) (list (list 'line 0 h) '(close))))]
    [("flowChartDocument")
     (shape (list (list 'move 0 0) (list 'line w 0) (list 'line w (* 0.8 h)) (list 'curve (/ w 2) (* 0.8 h) (/ w 2) (* 1.1 h) 0 (* 0.93 h)) '(close)) (list 0 0 w (* 0.8 h)))]
    [("heart")
     (define-values (cx top) (values (/ w 2) (/ h 4)))
     (shape (list (list 'move cx top) (list 'curve (* 0.71 w) (* -0.33 h) (* 1.52 w) top cx h) (list 'curve (* -0.52 w) top (* 0.29 w) (* -0.33 h) cx top) '(close))
            (inside (/ w 6) (/ h 4)))]
    [("cloud")
     ;; round the middle, as far out as any of its bulges goes
     (define bulges '((0.27 0.38 0.2 0.28) (0.5 0.27 0.2 0.25) (0.74 0.33 0.19 0.26) (0.82 0.6 0.18 0.24) (0.55 0.72 0.25 0.26) (0.25 0.68 0.22 0.25) (0.5 0.5 0.33 0.3)))
     (shape (apply polygon
                   (for/list ([i (in-range 120)])
                     (define a (* 2 pi (/ i 120)))
                     (define-values (ux uy) (values (cos a) (sin a)))
                     (define out (for/fold ([out 0.1]) ([b (in-list bulges)]) (max out (reach (- 0.5 (first b)) (- 0.5 (second b)) ux uy (third b) (fourth b)))))
                     (list (* w (+ 0.5 (* out ux))) (* h (+ 0.5 (* out uy))))))
            oval-text)]
    [("wedgeRectCallout") (balloon box full)]
    [("wedgeRoundRectCallout") (let ([o (round 0.16667)]) (balloon (outline-steps o) (outline-text o)))]
    [("wedgeEllipseCallout" "cloudCallout") (balloon (ellipse (/ w 2) (/ h 2) (/ w 2) (/ h 2)) oval-text)]
    [("leftBracket" "rightBracket" "leftBrace" "rightBrace" "bracketPair" "bracePair")
     (define r (min (/ h 4) (* side 0.0833 (if (regexp-match? #rx"Pair" name) 2 1))))
     (define wide (if (regexp-match? #rx"Pair" name) (min r (/ w 2)) w))
     (define (left)
       (if (regexp-match? #rx"race" name)
           (let ([x (/ wide 2)] [y (* h (part "adj2" 50000))])
             (append (list (list 'move wide h)) (arc wide (- h r) x r 90 90) (list (list 'line x (+ y r))) (arc 0 (+ y r) x r 0 -90)
                     (arc 0 (- y r) x r 90 -90) (list (list 'line x r)) (arc wide r x r 180 90)))
           (append (list (list 'move wide h)) (arc wide (- h r) wide r 90 90) (list (list 'line 0 r)) (arc wide r wide r 180 90))))
     (define (right) (laid (left) (lambda (x y) (values (- w x) y))))
     (lines (case name [("leftBracket" "leftBrace") (left)] [("rightBracket" "rightBrace") (right)] [else (append (left) (right))]))]
    [("line" "straightConnector1") (connector (list 0 0) (list w h))]
    [("lineInv") (connector (list 0 h) (list w 0))]
    [("bentConnector2") (connector (list 0 0) (list w 0) (list w h))]
    [("bentConnector3") (define x (* w (free "adj1" 50000))) (connector (list 0 0) (list x 0) (list x h) (list w h))]
    [("bentConnector4")
     (define-values (x y) (values (* w (free "adj1" 50000)) (* h (free "adj2" 50000))))
     (connector (list 0 0) (list x 0) (list x y) (list w y) (list w h))]
    [("bentConnector5")
     (define-values (x y x2) (values (* w (free "adj1" 50000)) (* h (free "adj2" 50000)) (* w (free "adj3" 50000))))
     (connector (list 0 0) (list x 0) (list x y) (list x2 y) (list x2 h) (list w h))]
    [("curvedConnector2") (lines (list (list 'move 0 0) (list 'curve (/ w 2) 0 w (/ h 2) w h)))]
    [("curvedConnector3" "curvedConnector4" "curvedConnector5")
     (define x (* w (free "adj1" 50000)))
     (lines (list (list 'move 0 0) (list 'curve (/ x 2) 0 x (/ h 4) x (/ h 2)) (list 'curve x (* 3/4 h) (/ (+ x w) 2) h w h)))]
    [else (outline box full #f #f)]))

;; How far a line from x, y goes that way until it leaves an ellipse round 0, 0, or 0 when it does not meet it.
(define (reach x y ux uy rx ry)
  (define-values (a b c) (values (+ (sqr (/ ux rx)) (sqr (/ uy ry))) (+ (/ (* x ux) rx rx) (/ (* y uy) ry ry)) (+ (sqr (/ x rx)) (sqr (/ y ry)) -1)))
  (define under (- (* b b) (* a c)))
  (if (negative? under) 0 (max 0 (/ (- (sqrt under) b) a))))
;; With points between its corners, for an outline that closes.
(define (dense points)
  (append* (for/list ([a (in-list points)] [b (in-list (append (cdr points) (list (car points))))])
             (for/list ([i (in-range 24)]) (define t (/ i 24)) (cons (+ (car a) (* t (- (car b) (car a)))) (+ (cdr a) (* t (- (cdr b) (cdr a)))))))))
;; The same corners the other way round, so that after it is mirrored it goes clockwise again.
(define (reverse-polygon steps) (apply polygon (reverse (map cdr (drop-right steps 1)))))

(define (map-step s f)
  (cons (car s) (let on ([ns (cdr s)]) (if (null? ns) '() (let-values ([(x y) (f (car ns) (cadr ns))]) (list* x y (on (cddr ns))))))))
(define (turned-steps steps w h degrees flip-h? flip-v?)
  (cond
    [(and (zero? degrees) (not flip-h?) (not flip-v?)) steps]
    [else
     (define-values (cx cy a) (values (/ w 2) (/ h 2) (degrees->radians degrees)))
     (define-values (c s) (values (cos a) (sin a)))
     (for/list ([step (in-list steps)])
       (map-step step (lambda (x y)
                        (define-values (dx dy) (values (if flip-h? (- cx x) (- x cx)) (if flip-v? (- cy y) (- y cy))))
                        (values (+ cx (- (* c dx) (* s dy))) (+ cy (* s dx) (* c dy))))))]))

(struct place (x y w h degrees flip-h? flip-v?))
(define (in-group its cx cy cw ch)
  (define-values (sx sy) (values (if (positive? cw) (/ (place-w its) cw) 1.0) (if (positive? ch) (/ (place-h its) ch) 1.0)))
  (define-values (mx my) (values (+ (place-x its) (/ (place-w its) 2)) (+ (place-y its) (/ (place-h its) 2))))
  (define a (degrees->radians (place-degrees its)))
  (lambda (p)
    (define-values (w h) (values (* sx (place-w p)) (* sy (place-h p))))
    (define dx (- (+ (place-x its) (* sx (- (place-x p) cx)) (/ w 2)) mx))
    (define dy (- (+ (place-y its) (* sy (- (place-y p) cy)) (/ h 2)) my))
    (define-values (fx fy) (values (if (place-flip-h? its) (- dx) dx) (if (place-flip-v? its) (- dy) dy)))
    (define-values (px py) (values (+ mx (- (* (cos a) fx) (* (sin a) fy))) (+ my (* (sin a) fx) (* (cos a) fy))))
    (define mirrored? (not (eq? (place-flip-h? its) (place-flip-v? its))))
    (define d (+ (place-degrees its) (if mirrored? (- (place-degrees p)) (place-degrees p))))
    (place (- px (/ w 2)) (- py (/ h 2)) w h (- d (* 360 (floor (/ d 360))))
           (not (eq? (place-flip-h? its) (place-flip-h? p))) (not (eq? (place-flip-v? its) (place-flip-v? p))))))

(define (turned-room w h room around of-shape of-words)
  (define-values (rw rh) (values (third room) (fourth room)))
  (define-values (dx dy a) (values (- (+ (first room) (/ rw 2)) (/ w 2)) (- (+ (second room) (/ rh 2)) (/ h 2)) (degrees->radians around)))
  (define-values (cx cy) (values (+ (/ w 2) (- (* (cos a) dx) (* (sin a) dy))) (+ (/ h 2) (* (sin a) dx) (* (cos a) dy))))
  (define-values (wide high) (if (memv of-words '(0 180)) (values rw rh) (values rh rw)))
  (define turn (let ([t (+ of-shape of-words)]) (- t (* 360 (floor (/ t 360))))))
  (values (list (- cx (/ wide 2)) (- cy (/ high 2)) wide high) (and (< 0.5 turn 359.5) turn)))

;; ---- drawn by the file itself -----------------------------------------------------------------------

(define most-guides 5000)
(define most-steps 100000)
(define (custom-outline e w h)
  ;; Guides are worked out in the size of the shape's own drawing, which is the box's in the file's units, or what a path says of itself.
  (define-values (gw gh) (values (* w 12700.0) (* h 12700.0)))
  (define names (make-hash))
  (for ([(k v) (in-hash (standard-names gw gh))]) (hash-set! names k v))
  (define (value s)
    (define v (or (hash-ref names s #f) (let ([m (regexp-match #px"^-?[0-9]{1,15}([.][0-9]{1,10})?$" s)]) (and m (exact->inexact (string->number s 10)))) 0.0))
    (if (rational? v) v 0.0))
  (for ([list-name (in-list '("avLst" "gdLst"))])
    (for ([g (in-list (named (first-named e list-name) "gd"))] [_ (in-range most-guides)])
      (hash-set! names (x-attr g 'name "") (worked-out (string-split (x-attr g 'fmla "")) value))))
  (define left most-steps)
  (define all
    (for/list ([p (in-list (named (first-named e "pathLst") "path"))])
      (define-values (pw ph) (values (number-in p 'w) (number-in p 'h)))
      (define-values (sx sy) (values (/ w (if (and pw (positive? pw)) pw (max 1.0 gw))) (/ h (if (and ph (positive? ph)) ph (max 1.0 gh)))))
      (define-values (x y) (values 0.0 0.0))
      (define-values (from-x from-y) (values 0.0 0.0))
      (define open? #f)            ; a part has begun
      (define (place pt) (values (* sx (value (x-attr pt 'x "0"))) (* sy (value (x-attr pt 'y "0")))))
      (define (to! nx ny) (set! x nx) (set! y ny))
      (define (begun steps) (if open? steps (begin (set! open? #t) (set!-values (from-x from-y) (values x y)) (cons (list 'move x y) steps))))
      (define steps
        (for/fold ([out '()] #:result (append* (reverse out))) ([s (in-list (x-elements p))] #:break (<= left 0))
          (set! left (sub1 left))
          (define points (for/list ([pt (in-list (named s "pt"))]) (call-with-values (lambda () (place pt)) list)))
          (define made
            (case (local-name s)
              [("moveTo") (if (pair? points)
                              (begin (apply to! (car points)) (set!-values (from-x from-y) (values x y)) (set! open? #t) (list (list 'move x y)))
                              '())]
              [("lnTo") (if (pair? points) (let ([steps (begun (list (cons 'line (car points))))]) (apply to! (car points)) steps) '())]
              [("cubicBezTo") (if (>= (length points) 3)
                                  (let ([steps (begun (list (cons 'curve (append* (take points 3)))))]) (apply to! (third points)) steps)
                                  '())]
              [("quadBezTo")
               (cond [(>= (length points) 2)
                      (define-values (c end) (values (first points) (second points)))
                      (define (toward a b) (+ a (* 2/3 (- b a))))
                      (define steps (begun (list (list 'curve (toward x (first c)) (toward y (second c)) (toward (first end) (first c)) (toward (second end) (second c))
                                                       (first end) (second end)))))
                      (apply to! end)
                      steps]
                     [else '()])]
              [("arcTo")
               (define-values (rx ry) (values (* sx (value (x-attr s 'wR "0"))) (* sy (value (x-attr s 'hR "0")))))
               (define-values (start sweep) (values (/ (value (x-attr s 'stAng "0")) 60000.0) (max -360.0 (min 360.0 (/ (value (x-attr s 'swAng "0")) 60000.0)))))
               (define a (degrees->radians start))
               (define curves (arc (- x (* rx (cos a))) (- y (* ry (sin a))) rx ry start sweep))
               (define steps (begun curves))
               (define end (cdr (last curves)))
               (to! (fifth end) (sixth end))
               steps]
              [("close") (if open? (begin (set! open? #f) (to! from-x from-y) (list '(close))) '())]
              [else '()]))
          (cons made out)))
      (cons (not (equal? (x-attr p 'fill) "none")) steps)))
  (define rect (first-named e "rect"))
  (define text
    (if rect
        (let-values ([(l t r b) (apply values (for/list ([k (in-list '(l t r b))]) (/ (value (x-attr rect k "0")) 12700.0)))])
          (if (and (<= 0 l r (+ w 1)) (<= 0 t b (+ h 1)) (< l r) (< t b)) (list l t (- r l) (- b t)) (list 0 0 w h)))
        (list 0 0 w h)))
  (outline (append-map cdr all) text (andmap (lambda (p) (not (car p))) all) #t))

(define (standard-names w h)
  (define side (min w h))
  (hash "w" w "h" h "l" 0.0 "t" 0.0 "r" w "b" h "hc" (/ w 2) "vc" (/ h 2) "ss" side "ls" (max w h)
        "wd2" (/ w 2) "wd3" (/ w 3) "wd4" (/ w 4) "wd5" (/ w 5) "wd6" (/ w 6) "wd8" (/ w 8) "wd10" (/ w 10) "wd12" (/ w 12) "wd32" (/ w 32)
        "hd2" (/ h 2) "hd3" (/ h 3) "hd4" (/ h 4) "hd5" (/ h 5) "hd6" (/ h 6) "hd8" (/ h 8)
        "ssd2" (/ side 2) "ssd4" (/ side 4) "ssd6" (/ side 6) "ssd8" (/ side 8) "ssd16" (/ side 16) "ssd32" (/ side 32)
        "cd2" 10800000.0 "cd4" 5400000.0 "cd8" 2700000.0 "3cd4" 16200000.0 "3cd8" 8100000.0 "5cd8" 13500000.0 "7cd8" 18900000.0))

;; A guide's formula (20.1.9.11). Angles are in 60,000ths of a degree.
(define (worked-out words value)
  (define (arg i) (if (< i (length words)) (value (list-ref words i)) 0.0))
  (define-values (a b c) (values (arg 1) (arg 2) (arg 3)))
  (define (rad v) (degrees->radians (/ v 60000.0)))
  (define (over x y) (if (zero? y) 0.0 (/ x y)))
  (define made
    (case (if (null? words) "" (car words))
      [("val") a]
      [("*/") (over (* a b) c)]
      [("+-") (- (+ a b) c)]
      [("+/") (over (+ a b) c)]
      [("?:") (if (positive? a) b c)]
      [("abs") (abs a)]
      [("at2") (if (and (zero? a) (zero? b)) 0.0 (* 60000.0 (radians->degrees (atan b a))))]
      [("cos") (* a (cos (rad b)))]
      [("sin") (* a (sin (rad b)))]
      [("tan") (* a (tan (rad b)))]
      [("cat2") (* a (cos (if (and (zero? b) (zero? c)) 0 (atan c b))))]
      [("sat2") (* a (sin (if (and (zero? b) (zero? c)) 0 (atan c b))))]
      [("max") (max a b)]
      [("min") (min a b)]
      [("mod") (sqrt (+ (* a a) (* b b) (* c c)))]
      [("pin") (max a (min c b))]
      [("sqrt") (sqrt (max 0.0 a))]
      [else 0.0]))
  (if (rational? made) made 0.0))
