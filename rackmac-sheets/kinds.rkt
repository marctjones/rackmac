#lang racket/base
;; What a text in a cell stands for, for sorting and comparing: a number as people write it, or a day. A CSV file says neither, and nothing is ever
;; written back in another form.
(require racket/contract/base racket/list racket/string)
(provide
 (contract-out
  [written-number (-> string? (or/c #f real?))]                          ; "1,200.50", "(3)", "$5" and "12%"; a comma can be the decimal one
  [written-time (-> string? (or/c #f (and/c rational? exact?)))]         ; "16:48", "4:48:10 PM": the part of a day
  [day-order (-> (listof string?) (or/c #f 'ymd 'dmy 'mdy))]             ; how these all are written as days, or #f when one is none
  [written-day (-> string? (or/c 'ymd 'dmy 'mdy) (or/c #f exact-integer?))]))      ; a number that is larger for a later day

(define number-text #px"^\\s*(\\(?)([-+]?)\\p{Sc}?\\s?([-+]?)([0-9][0-9.,'\u00A0\u202F ]*|[.][0-9]+|,(?:[0-9]{1,2}|[0-9]{4,}))([eE][-+]?[0-9]+)?\\s?(%?)\\p{Sc}?(\\)?)\\s*$")
(define (written-number s)
  (define m (and (< 0 (string-length s) 40) (regexp-match number-text s)))
  (define digits (and m (plain-digits (fifth m))))
  (define n (and digits (string->number (string-append digits (or (sixth m) "")) 10)))
  (and (real? n)
       (< -1e300 n 1e300)
       (* (if (or (string=? (second m) "(") (string=? (third m) "-") (string=? (fourth m) "-")) -1 1)
          (if (string=? (seventh m) "%") 1/100 1)
          n)))
;; With a point for the decimals and nothing between the thousands, or #f.
(define (plain-digits s)
  (define tight (regexp-replace* #px"['\u00A0\u202F ]" (string-trim s) ""))
  (define last-mark (regexp-match-positions #px"[.,](?=[^.,]*$)" tight))
  (define (grouped mark) (regexp-match? (pregexp (string-append "^[0-9]{1,3}(?:[" mark "][0-9]{3})+$")) tight))
  (cond
    [(not last-mark) tight]
    [else
     (define mark (substring tight (caar last-mark) (cdar last-mark)))
     (define other (if (string=? mark ".") "," "."))
     (define-values (before after) (values (substring tight 0 (caar last-mark)) (substring tight (cdar last-mark))))
     (cond
       [(string-contains? before other)       ; 1,200.50 or 1.200,50
        (define whole (string-replace before other ""))
        (and (not (string-contains? whole mark)) (string-append whole "." after "0"))]
       [(string-contains? before mark) (and (grouped mark) (string-replace tight mark ""))]
       [(and (string=? mark ",") (grouped mark)) (string-replace tight mark "")]
       [else (string-append before "." after "0")])]))

(define time-text #px"^\\s*([0-9]{1,4}):([0-5]?[0-9])(?::([0-5]?[0-9]))?(?:\\s+([AaPp])[Mm])?\\s*$")
(define (written-time s)
  (define m (and (< (string-length s) 40) (regexp-match time-text s)))
  (define hour (and m (string->number (second m))))
  (define half (and m (fifth m) (string-upcase (fifth m))))
  (and m (or (not half) (<= hour 12))
       (/ (+ (* 3600 (cond [(not half) hour] [else (+ (modulo hour 12) (if (string=? half "P") 12 0))]))
             (* 60 (string->number (third m))) (if (fourth m) (string->number (fourth m)) 0))
          86400)))

(define day-text #px"^\\s*([0-9]{1,4})([-/.])([0-9]{1,2})\\2([0-9]{1,4})(?:[T ]+([0-9]{1,2}):([0-9]{2})(?::([0-9]{2}))?.*)?\\s*$")
(define (parts s) (let ([m (and (< (string-length s) 40) (regexp-match day-text s))])
                    (and m (append (map string->number (list (second m) (fourth m) (fifth m)))
                                   (list (third m) (string-length (second m)))
                                   (for/list ([t (in-list (cdr (cddddr m)))]) (if t (string->number t) 0))))))
(define (day-order all)
  (define found (map parts all))
  (define (every ok?) (andmap ok? found))
  (cond
    [(or (null? all) (not (andmap values found))) #f]
    [(every (lambda (p) (= (fifth p) 4))) 'ymd]
    [(ormap (lambda (p) (> (fifth p) 2)) found) #f]
    ;; 3/4/2026 can be either; a day after the 12th in any of them says which, and points are written where the day comes first
    [(every (lambda (p) (<= (second p) 12)))
     (if (or (ormap (lambda (p) (> (first p) 12)) found) (every (lambda (p) (string=? (fourth p) ".")))) 'dmy 'mdy)]
    [(every (lambda (p) (<= (first p) 12))) 'mdy]
    [else #f]))
(define (written-day s order)
  (define p (parts s))
  (define-values (year month day)
    (cond [(not p) (values 0 0 0)]
          [else (case order
                  [(ymd) (values (first p) (second p) (third p))]
                  [(dmy) (values (third p) (second p) (first p))]
                  [else (values (third p) (first p) (second p))])]))
  (and p (<= 1 month 12) (<= 1 day 31)
       (let ([full (if (< year 100) (+ year (if (< year 50) 2000 1900)) year)] [time (drop p 5)])
         (+ (* 86400 (+ day (* 31 (+ month (* 12 full))))) (* 3600 (first time)) (* 60 (second time)) (third time)))))
