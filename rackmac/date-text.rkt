#lang racket/base
;; Pure (no GUI): today's date as text, the ISO form (2026-09-30) the Library index and task dates read, and the
;; date with the time. The clock is a parameter so tests can fix it. Insert Date (insert-date.rkt) types these;
;; the Comments model (annotations.rkt) labels a comment with them. Moved out of insert-date.rkt by SEAMS
;; (docs/PLAN-2026-12-18-BEYOND-EMACS.md) so that the Comments model, which joins the shell, does not reach up
;; into a module of commands.
(require racket/format)
(provide current-clock date-string date-time-string)

;; Seconds since the epoch; a parameter so tests can fix the clock.
(define current-clock (make-parameter current-seconds))

(define (two n) (~r n #:min-width 2 #:pad-string "0"))
(define (date-string [secs ((current-clock))])
  (define d (seconds->date secs))
  (format "~a-~a-~a" (date-year d) (two (date-month d)) (two (date-day d))))
(define (date-time-string [secs ((current-clock))])
  (define d (seconds->date secs))
  (format "~a ~a:~a" (date-string secs) (two (date-hour d)) (two (date-minute d))))
