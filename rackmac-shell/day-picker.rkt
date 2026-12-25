#lang racket/base
;; How a command asks for a day (rackmac #899): in words or as a date, or picked from a calendar, where the picker shows. The answer is what was typed, since
;; "tomorrow" means another day when the command is run again; a day that is picked is a date. "none" is an answer too.
(require racket/contract/base racket/string
         (only-in "../rally/rally/main.rkt" button column format-date row signal signal-map signal-set! signal-view text text-field)
         (only-in "../rally/rally-kit/calendar.rkt" calendar day)
         (only-in "../rackmac-markdown/outline.rkt" date/c parse-date)
         "../rackmac-kernel/main.rkt" "date-words.rkt" "picker.rkt")
(provide day-type
         (contract-out
          [no-day? (-> string? boolean?)]                        ; nothing, or "none"
          [not-a-day (-> string? string?)]                       ; what is said of words that are no day
          ;; finish: is given what was answered, or #f. back: as for pick!.
          [pick-day! (->* (string? string? string? (-> (or/c #f string?) any)) (#:back (or/c #f (-> any))) void?)]))

(define-presentation-type day
  #:contract string? #:noun "day" #:examples '("tomorrow" "2027-01-08" "none") #:read values
  #:doc "A day, in words or as a date, or none.")

(define (no-day? words) (and (member (string-foldcase (string-trim words)) '("" "none")) #t))
(define (not-a-day words) (format "\u201C~a\u201D is not a day that Rackmac knows. Try tomorrow, Friday, in 2 weeks, Dec 21 or 2027-01-08." words))
(define (as-struct d) (apply day (parse-date d)))
(define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (as-date d) (format "~a-~a-~a" (date-year d) (two (date-month d)) (two (date-day d))))

(define (pick-day! title prompt initial finish #:back [back #f])
  (define give! (show-over! title (lambda () (asking prompt initial (lambda (answer) (give! answer)))) finish #:back back))
  (void))
(define (asking prompt initial give!)
  (define typed (signal initial))
  (define problem (signal ""))
  (define its-day (signal-map (lambda (words) (let ([d (and (not (no-day? words)) (day-from-words words (today)))]) (and d (as-struct d)))) typed))
  (define (answer! words) (if (or (no-day? words) (day-from-words words (today))) (give! words) (signal-set! problem (not-a-day words))))
  (column #:grow 1 #:gap 8 #:align 'stretch
          (text-field typed #:name prompt #:placeholder prompt #:on-edit (lambda (s) (signal-set! typed s) (signal-set! problem "")) #:on-enter answer!)
          ;; what the words mean, before they are given
          (text (signal-map (lambda (d problem) (cond [(not (string=? problem "")) problem] [d (format-date d 'full)] [else "Type a day and press Return, or choose one."])) its-day problem)
                #:wrap? #t #:foreground 'text-2 #:live 'polite)
          ;; at the month of the day that is typed
          (signal-view its-day (lambda (d) (calendar #:value d #:on-change (lambda (d) (give! (as-date d))))))
          (row #:gap 8 (button "Today" #:action (lambda () (give! (today)))) (button "No Date" #:action (lambda () (give! "none"))))))
