#lang racket/base
;; What a <filter>, or a filter that CSS names, does, as the steps that drawing.rkt has for `filtered`. Pure.
(require racket/contract/base racket/list racket/match racket/math racket/string "style.rkt" "tree.rkt" "values.rkt")
(provide
 (contract-out
  [uses-source? (-> (listof list?) any/c)]
  ;; look: an element's style. across, down: how large a unit is in the drawing's. bw, bh: what a part of one is of, where the filter's lengths are parts of the box
  ;; round what it is for. place: x, y, w, h in the filter's units as a box of the drawing. note!: is told what is left out, in words for the person.
  [effects-of (-> node? (-> node? style/c) real? real? real? real? (-> flonum? flonum? flonum? flonum? list?) (-> string? any) (or/c #f (listof list?)))]
  ;; #f from either: there is to be no effect at all, since what it gives is light alone, or the words are not valid.
  ;; blur(2px) drop-shadow(1px 2px 3px red); color: what currentColor is.
  [named-effects (-> string? rgba/c real? real? (-> string? any) (or/c #f (listof list?)))]))

(define most-effects 40)
(define modes '("normal" "multiply" "screen" "overlay" "darken" "lighten" "color-dodge" "color-burn" "hard-light" "soft-light" "difference" "exclusion" "hue" "saturation" "color" "luminosity"))
(define none '(0 0 0 0))

(define (effects-of n look across down bw bh place note!)
  (define parts? (equal? (node-attr n 'primitiveUnits) "objectBoundingBox"))
  (define-values (kx ky) (values (if parts? (* across bw) across) (if parts? (* down bh) down)))
  (define-values (_names _last out)
    (for/fold ([names (hash "SourceGraphic" 'source "SourceAlpha" 'alpha)] [last 'source] [out '()])
              ([e (in-list (node-elements n))] [_ (in-range most-effects)] #:when (regexp-match? #rx"^fe" (or (node-name e) "")))
      (define (input key) (define v (node-attr e key)) (cond [(not v) last] [(hash-ref names (string-trim v) #f)] [else last]))
      (define (number key usual) (or (number-in (node-attr e key)) usual))
      (define (two key usual) (match (numbers-in (node-attr e key "")) [(list a) (values a a)] [(list a b _ ...) (values a b)] [_ (values usual usual)]))
      (define at (length out))
      (define (one inputs kind . words) (list (list* at inputs kind words)))
      (define style (look e))
      (define flooded (let ([c (or (style-color style 'flood-color) '(0 0 0 1))]) (list (first c) (second c) (third c) (* (fourth c) (style-part style 'flood-opacity)))))
      (define its
        (case (node-name e)
          [("feGaussianBlur") (let-values ([(x y) (two 'stdDeviation 0.0)]) (one (list (input 'in)) 'blur (max 0.0 (* kx x)) (max 0.0 (* ky y))))]
          [("feOffset") (one (list (input 'in)) 'offset (* kx (number 'dx 0.0)) (* ky (number 'dy 0.0)))]
          [("feFlood")
           (define sides (for/list ([k '(x y width height)]) (number-in (node-attr e k))))
           (one '() 'flood flooded (and (andmap values sides) (apply place sides)))]
          [("feMerge") (one (for/list ([k (in-list (node-elements e))] #:when (equal? (node-name k) "feMergeNode")) (hash-ref names (string-trim (node-attr k 'in "")) last)) 'merge)]
          [("feBlend") (one (list (input 'in) (input 'in2)) 'blend (let ([m (node-attr e 'mode "normal")]) (if (member m modes) (string->symbol m) 'normal)))]
          [("feComposite")
           (one (list (input 'in) (input 'in2)) 'composite (match (node-attr e 'operator) [(and o (or "in" "out" "atop" "xor" "arithmetic" "lighter")) (string->symbol o)] [_ 'over])
                (number 'k1 0.0) (number 'k2 0.0) (number 'k3 0.0) (number 'k4 0.0))]
          [("feColorMatrix") (one (list (input 'in)) 'matrix (matrix-of (node-attr e 'type "matrix") (numbers-in (node-attr e 'values ""))))]
          [("feComponentTransfer") (one (list (input 'in)) 'transfer (for/list ([c '("feFuncR" "feFuncG" "feFuncB" "feFuncA")]) (table-of (findf (lambda (k) (equal? (node-name k) c)) (node-elements e)))))]
          [("feMorphology") (let-values ([(x y) (two 'radius 0.0)]) (one (list (input 'in)) 'grow (max 0.0 (* kx x)) (max 0.0 (* ky y)) (equal? (node-attr e 'operator) "dilate")))]
          [("feDropShadow") (let-values ([(x y) (two 'stdDeviation 2.0)]) (shadow at (input 'in) (* kx (number 'dx 2.0)) (* ky (number 'dy 2.0)) (* kx x) (* ky y) flooded))]
          [else
           (note! "some effects, such as light and noise")
           (if (member (node-name e) '("feImage" "feTurbulence" "feDiffuseLighting" "feSpecularLighting")) (one '() 'flood none #f) (one (list (input 'in)) 'merge))]))
      (define result (first (car (reverse its))))
      (values (let ([name (node-attr e 'result)]) (if name (hash-set names (string-trim name) result) names)) result (append out its))))
  ;; light on all of a thing is most of what shows of it, and so is noise that is alone
  (define (left-out? names) (for/or ([e (in-list (node-elements n))]) (member (node-name e) names)))
  (cond [(left-out? '("feDiffuseLighting")) #f]
        [(and (left-out? '("feSpecularLighting" "feTurbulence" "feImage")) (not (uses-source? out))) #f]
        [else out]))
;; Whether the picture itself, and not only its shape, is in what the last effect gives.
(define (uses-source? effects)
  (and (pair? effects)
       (let from ([name (first (last effects))])
         (cond [(eq? name 'source) #t] [(eq? name 'alpha) #f]
               [else (define e (assv name effects)) (and e (ormap from (second e)))]))))

(define (shadow at input dx dy across down color)
  (list (list at (list input) 'offset dx dy) (list (+ at 1) (list at) 'blur across down) (list (+ at 2) '() 'flood color #f)
        (list (+ at 3) (list (+ at 2) (+ at 1)) 'composite 'in 0.0 0.0 0.0 0.0) (list (+ at 4) (list (+ at 3) input) 'merge)))

(define same '(1.0 0.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 0.0 1.0 0.0))
(define (matrix-of type numbers)
  (define one (if (pair? numbers) (car numbers) #f))
  (case type
    [("saturate")
     (define s (or one 1.0))
     (define (row r g b) (list r g b 0.0 0.0))
     (append (row (+ 0.213 (* 0.787 s)) (- 0.715 (* 0.715 s)) (- 0.072 (* 0.072 s))) (row (- 0.213 (* 0.213 s)) (+ 0.715 (* 0.285 s)) (- 0.072 (* 0.072 s)))
             (row (- 0.213 (* 0.213 s)) (- 0.715 (* 0.715 s)) (+ 0.072 (* 0.928 s))) '(0.0 0.0 0.0 1.0 0.0))]
    [("hueRotate")
     (define-values (c s) (let ([r (degrees->radians (or one 0.0))]) (values (cos r) (sin r))))
     (define (at base by-c by-s) (+ base (* c by-c) (* s by-s)))
     (list (at 0.213 0.787 -0.213) (at 0.715 -0.715 -0.715) (at 0.072 -0.072 0.928) 0.0 0.0 (at 0.213 -0.213 0.143) (at 0.715 0.285 0.140) (at 0.072 -0.072 -0.283) 0.0 0.0
           (at 0.213 -0.213 -0.787) (at 0.715 -0.715 0.715) (at 0.072 0.928 0.072) 0.0 0.0 0.0 0.0 0.0 1.0 0.0)]
    [("luminanceToAlpha") (append (make-list 15 0.0) '(0.2125 0.7154 0.0721 0.0 0.0))]
    [else (if (= (length numbers) 20) numbers same)]))

;; What becomes of each value of a color's part, 0 to 255.
(define (table-of n)
  (define (number key usual) (or (and n (number-in (node-attr n key))) usual))
  (define places (and n (numbers-in (node-attr n 'tableValues ""))))
  (define make
    (match (and n (node-attr n 'type))
      ["linear" (let ([k (number 'slope 1.0)] [b (number 'intercept 0.0)]) (lambda (v) (+ (* k v) b)))]
      ["gamma" (let ([k (number 'amplitude 1.0)] [p (number 'exponent 1.0)] [b (number 'offset 0.0)]) (lambda (v) (+ (* k (if (zero? v) (if (zero? p) 1.0 0.0) (expt v (max 0.0 p)))) b)))]
      [(and kind (or "table" "discrete")) #:when (pair? places)
       (define its (list->vector places))
       (define count (vector-length its))
       (if (string=? kind "discrete")
           (lambda (v) (vector-ref its (min (sub1 count) (exact-floor (* v count)))))
           (lambda (v)
             (define at (* v (sub1 count)))
             (define low (min (sub1 count) (exact-floor at)))
             (define a (vector-ref its low))
             (+ a (* (- at low) (- (vector-ref its (min (sub1 count) (add1 low))) a)))))]
      [_ (lambda (v) v)]))
  (apply bytes (for/list ([i 256]) (max 0 (min 255 (exact-round (* 255 (max -1.0 (min 2.0 (make (/ i 255.0))))))))))) 

(define (named-effects words color across down note!)
  (let/ec stop
  (define (invalid) (stop #f))
  (define-values (_last out)
    (for/fold ([last 'source] [out '()]) ([m (in-list (regexp-match* #px"([-a-z]+)\\(((?:[^()]|\\([^()]*\\))*)\\)" words #:match-select cdr))] [_ (in-range 8)])
      (define at (length out))
      (define inside (string-trim (second m)))
      (define amount
        (cond [(string=? inside "") 1.0]
              [(member (first m) '("opacity" "saturate" "grayscale" "brightness" "contrast" "invert" "sepia")) (define v (and (regexp-match? #px"^[-+.0-9eE]+%?$" inside) (length-in inside #:whole 1.0))) (if (and v (>= v 0.0)) v (invalid))]
              [else 1.0]))
      (define (by numbers) (list (list at (list last) 'matrix numbers)))
      (define its
        (case (first m)
          [("blur") (let ([s (if (string=? inside "") 0.0 (or (and (not (regexp-match? #rx"%" inside)) (length-in inside)) (invalid)))])
             (when (< s 0.0) (invalid))
             (list (list at (list last) 'blur (* across s) (* down s))))]
          [("drop-shadow")
           (define its-color (for/or ([w (in-list (regexp-match* #px"[-a-zA-Z]+\\([^()]*\\)|\\S+" inside))]) (and (not (length-in w)) (color-in w))))
           (define lengths (filter values (map length-in (string-split (regexp-replace* #px"[-a-zA-Z]+\\([^()]*\\)" inside " ")))))
           (match lengths
             [(list dx dy more ...) (let ([s (/ (if (pair? more) (car more) 0.0) 2)]) (shadow at last (* across dx) (* down dy) (* across s) (* down s) (or its-color color)))]
             [_ '()])]
          [("opacity") (by (append (take same 18) (list (max 0.0 (min 1.0 amount)) 0.0)))]
          [("saturate") (by (matrix-of "saturate" (list amount)))]
          [("grayscale") (by (matrix-of "saturate" (list (- 1.0 (min 1.0 amount)))))]
          [("hue-rotate") (by (matrix-of "hueRotate" (list (or (degrees inside) (invalid)))))]
          [("brightness") (by (list amount 0.0 0.0 0.0 0.0 0.0 amount 0.0 0.0 0.0 0.0 0.0 amount 0.0 0.0 0.0 0.0 0.0 1.0 0.0))]
          [("contrast" ) (let ([b (- 0.5 (/ amount 2))]) (by (list amount 0.0 0.0 0.0 b 0.0 amount 0.0 0.0 b 0.0 0.0 amount 0.0 b 0.0 0.0 0.0 1.0 0.0)))]
          [("invert") (let ([k (- 1.0 (* 2 amount))]) (by (list k 0.0 0.0 0.0 amount 0.0 k 0.0 0.0 amount 0.0 0.0 k 0.0 amount 0.0 0.0 0.0 1.0 0.0)))]
          [else (note! "some effects") '()]))
      (values (if (null? its) last (first (car (reverse its)))) (append out its))))
  out))
(define (degrees words)
  (match (regexp-match #px"^([-+.0-9eE]+)(deg|rad|grad|turn)?$" (if (string=? words "") "0" words))
    [(list _ n unit)
     (define v (number-in n))
     (and v (case unit [("rad") (radians->degrees v)] [("grad") (* 0.9 v)] [("turn") (* 360.0 v)] [("deg") v] [else (and (= v 0.0) v)]))]
    [_ #f]))
