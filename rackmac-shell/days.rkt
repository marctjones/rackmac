#lang racket/base
;; How a command asks for a day, and what a person's words for one mean. A day is "2027-01-08". A part has all of it by `(require rackmac/days)`, which takes
;; no grant (rackmac #1023). The question itself is in day-picker.rkt, which this does not load: parts get this before there is a window.
;;
;;   (make-argument 'day day-type #:prompt "Due (tomorrow, Friday, in 2 weeks, Dec 21, none)")
;;   (day-from-words "next friday" (today))         ; or #f
(require racket/contract/base racket/string "../rackmac-kernel/main.rkt" (only-in "date-words.rkt" clock-time day-from-words today))
(provide day-type today clock-time day-from-words
         (contract-out
          [no-day? (-> string? boolean?)]                        ; nothing, or "none"
          [not-a-day (-> string? string?)]))                     ; what is said of words that are no day

(define-presentation-type day
  #:contract string? #:noun "day" #:examples '("tomorrow" "2027-01-08" "none") #:read values
  #:doc "A day, in words or as a date, or none.")

(define (no-day? words) (and (member (string-foldcase (string-trim words)) '("" "none")) #t))
(define (not-a-day words) (format "\u201C~a\u201D is not a day that Rackmac knows. Try tomorrow, Friday, in 2 weeks, Dec 21 or 2027-01-08." words))
