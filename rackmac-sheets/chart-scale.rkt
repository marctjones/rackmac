#lang racket/base
;; The arithmetic of a chart: from where to where an axis goes and where its lines are, and how values stand on each other. Pure.
(require racket/contract/base racket/list racket/math)
(define row/c (vectorof (or/c #f real?) #:flat? #t))
(provide
 (contract-out
  ;; From low to high with a line at each of ticks, in order; log: the base, or #f.
  [struct scale ([low real?] [high real?] [ticks (listof real?)] [log (or/c #f real?)] [backwards? boolean?])]
  ;; For values from least to most. least-room: how many lines there is room for. The next three are what the file asks for. zero?: whether the axis
  ;; begins at zero in any case, as bars do.
  [make-scale (->* (real? real? exact-positive-integer?) (#:low (or/c #f real?) #:high (or/c #f real?) #:step (or/c #f real?) #:zero? boolean? #:log (or/c #f real?) #:backwards? boolean?)
                   scale?)]
  [scale-part (-> scale? real? real?)]                 ; where a value is between the ends, 0 to 1; outside it for one that is beyond them
  ;; Rows of values, one a series, as (cons from to) for each point, or #f where one is missing. mode: #f, 'sum or 'percent, which is of 1.
  [stack-values (-> (listof row/c) (or/c #f 'sum 'percent) (listof (vectorof (or/c #f (cons/c real? real?)) #:flat? #t)))]))

(struct scale (low high ticks log backwards?) #:transparent)

(define most-ticks 200)
;; The first of 1, 2, 5, 10, 20 ... times a power of ten that is no less.
(define (nice-step rough)
  (define power (expt 10 (order-of rough)))
  (for/first ([m (in-list '(1 2 5 10))] #:when (>= (* m power 1.000001) rough)) (* m power)))
(define (order-of v) (let ([n (floor (/ (log (exact->inexact v)) (log 10)))]) (inexact->exact n)))

(define (make-scale least most lines #:low [low #f] #:high [high #f] #:step [step #f] #:zero? [zero? #f] #:log [base #f] #:backwards? [backwards? #f])
  (if (and base (> base 1) (> most 0))
      (log-scale (if (> least 0) least (/ most base base)) most base low high backwards?)
      (plain-scale (exactly least) (exactly most) lines (and low (exactly low)) (and high (exactly high)) (and step (exactly step)) zero? backwards?)))
;; As it is written: 0.3 is 3/10, and not the number nearest to it that a computer has.
(define (exactly v) (if (exact? v) v (string->number (number->string v) 10 'number-or-false 'decimal-as-exact)))

;; Exact all through, or a line would be at 0.30000000000000004. Values that are near each other and far from zero have an axis that begins near them,
;; as in Excel: when they differ by less than a sixth of the largest.
(define (plain-scale least most lines low high step zero? backwards?)
  (define near? (and (not zero?) (or (and (> least 0) (< (- most least) (* 1/6 most))) (and (< most 0) (< (- most least) (* -1/6 least))))))
  (define from (or low (if near? least (min 0 least))))
  (define to (let ([to (or high (if near? most (max 0 most)))]) (if (> to from) to (+ from (if (= from 0) 1 (abs from))))))
  (define its-step
    (let ([asked (and step (> step 0) (<= (/ (- to from) step) most-ticks) step)]) (or asked (nice-step (/ (- to from) (max 1 lines))))))
  (define start (or low (* its-step (floor (/ from its-step)))))
  ;; with room above the largest one
  (define end (or high (let ([e (* its-step (ceiling (/ to its-step)))]) (if (and (= e most) (not (= most 0))) (+ e its-step) e))))
  (define stop (if (> end start) end (+ start its-step)))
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
