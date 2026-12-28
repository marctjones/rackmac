#lang racket/base
;; The arithmetic of a chart: from where to where an axis goes and where its lines are, how values stand on each other, and how the words along an axis find room. Pure.
(require racket/contract/base racket/list racket/math racket/string)
(define row/c (vectorof (or/c #f real?) #:flat? #t))
(provide
 (contract-out
  ;; From low to high with a line at each of ticks, in order; log: the base, or #f.
  [struct scale ([low real?] [high real?] [ticks (listof real?)] [log (or/c #f real?)] [backwards? boolean?])]
  ;; For values from least to most. least-room: how many lines there is room for. The next three are what the file asks for. zero?: whether the axis
  ;; begins at zero in any case, as bars do. under?: whether an axis that does not begin at zero leaves room under the least value.
  [make-scale (->* (real? real? exact-positive-integer?) (#:low (or/c #f real?) #:high (or/c #f real?) #:step (or/c #f real?) #:zero? boolean? #:under? boolean? #:log (or/c #f real?) #:backwards? boolean?)
                   scale?)]
  [scale-part (-> scale? real? real?)]                 ; where a value is between the ends, 0 to 1; outside it for one that is beyond them
  ;; Rows of values, one a series, as (cons from to) for each point, or #f where one is missing. mode: #f, 'sum or 'percent, which is of 1.
  ;; Lines no wider than room, broken at spaces. A word that is wider has a line of its own.
  [wrapped (-> string? real? (-> string? real?) (listof string?))]
  ;; How the words of categories stand below a chart. turn: in degrees clockwise, from -90, read from below, over 0, level, to 90, read from above. Turned ones end
  ;; at their place on the axis, or begin there where they go down. each: 2 for every second one. high: the room they take. For words with a step from one to the next, in lines of that height, with no more than most-high below. asked, every: what the file says.
  [struct label-plan ([turn (real-in -90 90)] [each exact-positive-integer?] [high real?])]
  [plan-labels (->* ((vectorof string? #:flat? #t) (>/c 0) (>/c 0) real? (-> string? real?)) (#:asked (or/c #f real?) #:every (or/c #f exact-positive-integer?)) label-plan?)]
  ;; How long turned words may be to go no more than so far down, and how far they go aside.
  [label-plan-room (-> label-plan? (>/c 0) real?)]
  [label-plan-aside (-> label-plan? real? real?)]
  [stack-values (-> (listof row/c) (or/c #f 'sum 'percent) (listof (vectorof (or/c #f (cons/c real? real?)) #:flat? #t)))]))

(struct scale (low high ticks log backwards?) #:transparent)
(struct label-plan (turn each high) #:transparent)
;; Of a turn in degrees, without its direction: how far words of length 1 go down, and aside.
(define (down-of turn) (if (= (abs turn) 90) 1 (sin (degrees->radians (abs turn)))))
(define (aside-of turn) (if (= (abs turn) 90) 0 (cos (degrees->radians turn))))

(define (wrapped s room width-of)
  (define-values (lines last)
    (for/fold ([lines '()] [now #f]) ([word (in-list (string-split s))])
      (define longer (if now (string-append now " " word) word))
      (if (or (not now) (<= (width-of longer) room)) (values lines longer) (values (cons now lines) word))))
  (reverse (if last (cons last lines) lines)))

(define most-lines 5)
(define most-level 60)          ; categories; more never have room side by side
(define (plan-labels words step line most-high width-of #:asked [asked #f] #:every [every #f])
  (define n (vector-length words))
  (define (shown each) (for/list ([w (in-vector words 0 n each)]) w))
  (define first-each (or every 1))
  (define room (- (* step first-each) (* 1/2 line)))
  (define turned? (and asked (>= (abs asked) 1)))
  ;; as they are, if every word has room and there are few lines
  (define lines
    (and (not turned?) (<= (/ n first-each) most-level)
         (for/fold ([most 1]) ([w (in-list (shown first-each))])
           (define its (wrapped w room width-of))
           #:break (not most)
           (and (<= (length its) most-lines) (<= (* line (length its)) (max line most-high)) (andmap (lambda (l) (<= (width-of l) room)) its) (max most (length its))))))
  (cond
    [lines (label-plan 0 first-each (* lines line))]
    [(and asked (not turned?))       ; the file wants them level: as many as there is room for
     (define widest (for/fold ([m 0]) ([w (in-list (shown (max 1 (quotient n 300))))]) (max m (width-of w))))
     (label-plan 0 (max first-each (exact-ceiling (/ (+ (min widest (* 9 line)) (* 1/2 line)) step))) line)]
    [else
     ;; as far apart as lines are that lie beside each other; a slant that nobody asked for is taken where every one has room so
     (define (apart turn) (/ line (down-of turn)))
     (define turn (cond [turned? (max -90 (min 90 asked))] [(<= (apart slant) (* step first-each)) slant] [else -90]))
     (define (longest each) (for/fold ([m 0]) ([w (in-list (shown each))]) (max m (width-of w))))
     ;; words that hardly slant may also stand after each other
     (define after-each-other (+ (* (aside-of turn) (longest (max first-each (quotient n 300)))) (apart -90)))
     (define each (max first-each (exact-ceiling (/ (min (apart turn) (if (< (abs turn) 30) after-each-other +inf.0)) step))))
     (label-plan turn each (min most-high (+ (* (down-of turn) (longest each)) (* (aside-of turn) line))))]))
(define slant -45)
(define (label-plan-room p line) (max 0 (/ (- (label-plan-high p) (* (aside-of (label-plan-turn p)) line)) (down-of (label-plan-turn p)))))
(define (label-plan-aside p long) (* (aside-of (label-plan-turn p)) long))

(define most-ticks 200)
;; The first of 1, 2, 5, 10, 20 ... times a power of ten that is no less.
(define (nice-step rough)
  (define power (expt 10 (order-of rough)))
  (for/first ([m (in-list '(1 2 5 10))] #:when (>= (* m power 1.000001) rough)) (* m power)))
(define (order-of v) (let ([n (floor (/ (log (exact->inexact v)) (log 10)))]) (inexact->exact n)))

(define (make-scale least most lines #:low [low #f] #:high [high #f] #:step [step #f] #:zero? [zero? #f] #:under? [under? #f] #:log [base #f] #:backwards? [backwards? #f])
  (if (and base (> base 1) (> most 0))
      (log-scale (if (> least 0) least (/ most base base)) most base low high backwards?)
      (plain-scale (exactly least) (exactly most) lines (and low (exactly low)) (and high (exactly high)) (and step (exactly step)) zero? under? backwards?)))
;; As it is written: 0.3 is 3/10, and not the number nearest to it that a computer has.
(define (exactly v) (if (exact? v) v (string->number (number->string v) 10 'number-or-false 'decimal-as-exact)))

;; Steps from nice-step's on, each the next larger one.
(define (next-step s) (nice-step (* s 1.01)))

;; Exact all through, or a line would be at 0.30000000000000004. Values that are near each other and far from zero have an axis that begins near them,
;; as in Excel: when they differ by less than a sixth of the largest. Excel leaves room beyond the outermost values, a twentieth of what they differ by, and half
;; of it on the side of zero where the axis does not go there (Microsoft's article 214075).
(define (plain-scale least most lines low high step zero? under? backwards?)
  (define near? (and (not zero?) (or (and (> least 0) (< (- most least) (* 1/6 most))) (and (< most 0) (< (- most least) (* -1/6 least))))))
  (define-values (some half) (values (* 1/20 (- most least)) (if under? (* 1/2 (- most least)) 0)))
  (define from (or low (cond [(< least 0) (- least some)] [near? (- least half)] [else 0])))
  (define to (let ([to (or high (cond [(> most 0) (+ most some)] [near? (+ most half)] [else 0]))]) (if (> to from) to (+ from (if (= from 0) 1 (abs from))))))
  (define (ends its-step)
    (define start (or low (* its-step (floor (/ from its-step)))))
    ;; with room above the largest one
    (define end (or high (let ([e (* its-step (ceiling (/ to its-step)))]) (if (and (= e most) (not (= most 0))) (+ e its-step) e))))
    (values start (if (> end start) end (+ start its-step))))
  (define its-step
    (or (and step (> step 0) (<= (/ (- to from) step) most-ticks) step)
        (let ([first-one (nice-step (/ (- to from) (max 1 lines)))])
          ;; the room above can be one step too many; where no step is right, the first one does
          (let fit ([s first-one] [tries 4])
            (define-values (start stop) (ends s))
            (cond [(<= (/ (- stop start) s) lines) s] [(= tries 0) first-one] [else (fit (next-step s) (sub1 tries))])))))
  (define-values (start stop) (ends its-step))
  (scale start stop (for/list ([i (in-range (add1 (min most-ticks (floor (/ (- stop start) its-step)))))]) (+ start (* i its-step))) #f backwards?))

(define (log-scale least most base low high backwards?)
  (define (power v round) (inexact->exact (round (/ (log (exact->inexact v)) (log base)))))
  (define from (power (if (and low (> low 0)) low least) floor))
  (define to (max (add1 from) (power (if (and high (> high 0)) high most) ceiling)))
  (scale (expt base from) (expt base to) (for/list ([i (in-range from (add1 (min to (+ from most-ticks))))]) (expt base i)) base backwards?))

(define (scale-part s v)
  (define-values (low high) (values (scale-low s) (scale-high s)))
  (define part
    (if (scale-log s)
        (if (> v 0) (/ (- (log (exact->inexact v)) (log (exact->inexact low))) (- (log (exact->inexact high)) (log (exact->inexact low)))) 0)
        (/ (- v low) (- high low))))
  (if (scale-backwards? s) (- 1 part) part))

;; Those above zero stand on each other, and those below hang from each other.
(define (stack-values rows mode)
  (define n (for/fold ([n 0]) ([r (in-list rows)]) (max n (vector-length r))))
  (define (value r i) (and (< i (vector-length r)) (vector-ref r i)))
  (define whole
    (and (eq? mode 'percent) (for/vector #:length n ([i (in-range n)]) (let ([sum (for/sum ([r (in-list rows)]) (abs (or (value r i) 0)))]) (if (= sum 0) 1 sum)))))
  (define-values (above below) (values (make-vector n 0) (make-vector n 0)))
  (for/list ([r (in-list rows)])
    (for/vector #:length n ([i (in-range n)])
      (define v (let ([v (value r i)]) (and v (if whole (/ v (vector-ref whole i)) v))))
      (cond [(not v) #f]
            [(not mode) (cons 0 v)]
            [else (define side (if (< v 0) below above))
                  (define from (vector-ref side i))
                  (vector-set! side i (+ from v))
                  (cons from (+ from v))]))))
