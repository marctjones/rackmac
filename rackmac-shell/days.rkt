#lang racket/base
;; `(require rackmac/days)` in a part, which takes no grant: how Rackmac asks for a day, and what a person's words for one mean (rackmac #1023). A day is
;; "2027-01-08".
;;
;;   (make-argument 'day day-type #:prompt "Due (tomorrow, Friday, in 2 weeks, Dec 21, none)")
;;   (day-from-words "next friday" (today))         ; or #f
(require "date-words.rkt" "day-picker.rkt")
(provide day-type no-day? not-a-day today clock-time day-from-words)
