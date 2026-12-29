#lang rackmac/part
;; Numbers as Org's tables have them, which is how Emacs's calculator shows them: whole numbers of any size are exact, others have 12 digits, of which 8 show.
;; A number is an exact integer or a `dec`. So a table that Emacs worked out stays the same when Rackmac works it out, and the other way round.
(require racket/list racket/math racket/string)
(provide (struct-out no-value) (struct-out dec) number make whole? value-of text->number number->text rounded-to formatted)

(struct dec (q) #:transparent)         ; one with a fraction, or that came from one: "2." and not "2"
(define usual-digits 12)
(define shown-digits 8)
;; A formula that uses the row above can double how long a number is with each row.
(define most (expt 10 1000))
(define most-dec (expt 10 300))
(define least (/ 1 most-dec))

(define (number x) (or (exact-integer? x) (dec? x)))
(define (whole? x) (exact-integer? x))
(define (value-of x) (if (dec? x) (dec-q x) x))
;; q, a number of Racket's, as one of these. fraction?: whether something with a fraction is in it.
(define (make q fraction? [digits usual-digits])
  (when (or (not (rational? q)) (> (abs q) (if fraction? most-dec most)) (and (not (zero? q)) (< (abs q) least))) (raise (no-value "the number is too large, or too close to 0")))
  (cond [(and (exact-integer? q) (not fraction?)) q]
        [else (dec (to-digits (if (exact? q) q (inexact->exact q)) digits))]))

;; Raised: there is no value for one cell. words: why, for the person.
(struct no-value (words))

;; Half goes up, away from 0.
(define (round-up q) (let ([n (floor (+ (abs q) 1/2))]) (if (negative? q) (- n) n)))
(define (rounded-to q places) (let ([scale (expt 10 places)]) (/ (round-up (* q scale)) scale)))
(define (to-digits q digits) (if (zero? q) 0 (rounded-to q (- digits (magnitude q)))))
;; How many digits stand before the point: 3 for 123.4, 0 for 0.12, -1 for 0.012.
(define (magnitude q)
  (define (digits n) (string-length (number->string n)))
  (define a (abs q))
  (define guess (- (digits (numerator a)) (digits (denominator a))))
  (let loop ([m (sub1 guess)]) (if (>= a (expt 10 m)) (loop (add1 m)) m)))

(define number-rx #px"^([-+]?)(\\d*)(?:([.])(\\d*))?(?:[eE]([-+]?\\d{1,4}))?$")
(define (text->number s)               ; or #f
  (define m (regexp-match number-rx s))
  (define-values (before after) (values (if m (third m) "") (or (and m (fifth m)) "")))
  (and m (not (string=? (string-append before after) ""))
       (let* ([q (* (string->number (string-append before after)) (expt 10 (- (if (sixth m) (string->number (string-trim (sixth m) "+" #:right? #f)) 0) (string-length after))))]
              [signed (if (string=? (second m) "-") (- q) q)])
         (make signed (and (or (fourth m) (sixth m)) #t)))))

;; mode: #f, or (list letter digits) as a formula's flags say: "f2", "n3", "s3", "e3".
;; reckoned: with how many digits it was; a number that is longer is written as 1.5e12.
(define (number->text x [mode #f] [reckoned usual-digits])
  (define digits (min shown-digits reckoned))
  (cond
    [(exact-integer? x) (number->string x)]
    [else
     (define q (dec-q x))
     (define how (if mode (first mode) "n"))
     (cond
       ;; what would show as nothing but zeros keeps its first digits
       [(and (string=? how "f") (not (zero? q)) (< (abs q) (expt 1/10 (max 0 (second mode))))) (number->text x (list "s" (max 1 (second mode))) reckoned)]
       [else
     (case how
       [("f") (fixed (rounded-to q (max 0 (second mode))) (max 0 (second mode)))]
       [else
        (define n (max 1 (if (and mode (positive? (second mode))) (second mode) digits)))
        (define r (to-digits q n))
        (define size (magnitude* r))
        (define-values (its-digits) (digits-of r size (if (= r q) #f n)))
        (define sign (if (negative? r) "-" ""))
        (string-append sign
                       (cond [(zero? r) "0."]
                             [(and (string=? how "n") (<= -1 size reckoned)) (placed its-digits size)]
                             [else (define before (if (string=? how "e") (add1 (modulo (sub1 size) 3)) 1))
                                   (define m (placed its-digits before))
                                   (string-append (if (string-suffix? m ".") (substring m 0 (sub1 (string-length m))) m) "e" (number->string (- size before)))]))])])]))
(define (magnitude* q) (if (zero? q) 1 (magnitude q)))
;; The digits of r without a point. A number that was rounded keeps its zeros at the end, as in 2.0816660.
(define (digits-of r size all)
  (define a (abs r))
  (cond [all (define s (number->string (inexact->exact (* a (expt 10 (- all size)))))) (string-append (make-string (max 0 (- all (string-length s))) #\0) s)]
        [else (let loop ([k (max 1 size)]) (if (integer? (* a (expt 10 (- k size)))) (trimmed (number->string (* a (expt 10 (- k size))))) (loop (add1 k))))]))
(define (trimmed s) (let ([t (car (regexp-match #px"^(?:.*[^0])?" s))]) (if (string=? t "") "0" t)))
(define (placed digits before)
  (define n (string-length digits))
  (cond [(<= before 0) (string-append "0." (make-string (- before) #\0) digits)]
        [(>= before n) (string-append digits (make-string (- before n) #\0) ".")]
        [else (string-append (substring digits 0 before) "." (substring digits before))]))
(define (fixed q places [point? #t])
  (define s (number->string (abs (inexact->exact (* q (expt 10 places))))))
  (define all (string-append (make-string (max 0 (- (add1 places) (string-length s))) #\0) s))
  (define cut (- (string-length all) places))
  (string-append (if (negative? q) "-" "") (substring all 0 cut) (if (or point? (positive? places)) "." "") (substring all cut)))

;; ------------------------------------------------------------------------------------------------ "%.2f"

;; s: what the cell would say. A format for numbers leaves words as they are.
(define format-rx #px"%([-+ 0#]*)(\\d{0,2})(?:[.](\\d{1,2}))?([sdfeg])")
(define (formatted pattern s)
  (define x (text->number s))
  (define (one all flags wide places kind)
    (define q (and x (if (> (abs (value-of x)) most-dec) (value-of x) (inexact->exact (exact->inexact (value-of x))))))     ; as a computer has it, so that 0.125 is 0.12
    (define text
      (case kind
        [("s") s]
        [("d") (number->string (truncate q))]
        [("f") (define p (if places (string->number places) 6)) (fixed (/ (round (* q (expt 10 p))) (expt 10 p)) p #f)]
        [("e") (with-exponent q (if places (string->number places) 6))]
        [else (general q (max 1 (if places (string->number places) 6)))]))
    (define signed (if (and (regexp-match? #rx"[+]" flags) (not (string=? kind "s")) (not (string-prefix? text "-"))) (string-append "+" text) text))
    (define room (max 0 (- (if (string=? wide "") 0 (string->number wide)) (string-length signed))))
    (cond [(regexp-match? #rx"-" flags) (string-append signed (make-string room #\space))]
          [(and (regexp-match? #rx"0" flags) (not (string=? kind "s")))
           (define sign (car (regexp-match #rx"^[-+]?" signed)))
           (string-append sign (make-string room #\0) (substring signed (string-length sign)))]
          [else (string-append (make-string room #\space) signed)]))
  (define parts (regexp-match* format-rx pattern #:match-select values #:gap-select? #t))
  (if (and (not x) (ormap (lambda (p) (and (pair? p) (not (string=? (fifth p) "s")))) parts))
      s
      (string-trim (string-append* (for/list ([p (in-list parts)]) (if (pair? p) (apply one p) (string-replace p "%%" "%")))))))
(define (with-exponent q places)
  (define r (if (zero? q) 0 (to-digits q (add1 places))))
  (define size (if (zero? r) 0 (sub1 (magnitude r))))
  (define e (number->string (abs size)))
  (string-append (fixed (/ r (expt 10 size)) places #f) "e" (if (negative? size) "-" "+") (if (< (string-length e) 2) "0" "") e))
(define (general q digits)
  (define r (if (zero? q) 0 (to-digits q digits)))
  (define size (if (zero? r) 0 (sub1 (magnitude r))))
  (define (short s) (if (regexp-match? #rx"[.]" s) (regexp-replace #px"[.]?0*$" s "") s))
  (if (or (< size -4) (>= size digits))
      (let ([m (regexp-match #rx"^(.*)(e.*)$" (with-exponent r (sub1 digits)))]) (string-append (short (second m)) (third m)))
      (short (fixed r (max 0 (- digits 1 size)) #f))))
