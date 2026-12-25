#lang racket/base
;; Times in words, where the person is.
(require racket/contract/base)
(provide (contract-out [date-in-words (-> real? (or/c #f string?))]      ; with the day of the week; #f for a year that the system has no date for
                       [time-in-words (->* (exact-integer?) (exact-integer?) string?)]))    ; short; now: what is today

(define month-names '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define day-names '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))
(define (day-of d) (format "~a ~a ~a" (date-day d) (list-ref month-names (sub1 (date-month d))) (date-year d)))
(define (clock d) (format "~a:~a~a" (date-hour d) (if (< (date-minute d) 10) "0" "") (date-minute d)))

(define (date-in-words seconds)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define d (seconds->date seconds))
    (format "~a, ~a, ~a" (list-ref day-names (date-week-day d)) (day-of d) (clock d))))
(define (time-in-words seconds [now (current-seconds)])
  (define d (seconds->date seconds))
  (define day (day-of d))
  (format "~a, ~a"
          (cond [(string=? day (day-of (seconds->date now))) "Today"] [(string=? day (day-of (seconds->date (- now 86400)))) "Yesterday"] [else day])
          (clock d)))
