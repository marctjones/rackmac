#lang racket/base
;; On which days a task that repeats was done, from the activity log (docs/OUTLINE-FORMAT.md, section 8), and how many times in a row (rackmac #769).
(require racket/contract/base racket/list racket/string "../rackmac-markdown/outline.rkt")
(provide
 (contract-out
  ;; Of the log's text: (cons note name) -> the words and days that it has, (listof (cons word day)). name: "^id", or the task's title.
  [log-entries (-> string? hash?)]
  ;; The days, from the first, that this task of the note was done. words: those that mean done.
  [days-done (-> hash? string? #:title string? #:id (or/c #f string?) #:words (listof string?) (listof date/c))]
  ;; How many times in a row, until now. every: as it is written, without the word every. A time may come late by half of the time between two.
  [streak (-> (listof date/c) string? date/c exact-nonnegative-integer?)]))

(define entry #px"^\\s*[-*+] (\\d{4}-\\d{2}-\\d{2}) \\d{2}:\\d{2} (\\S+) \\[\\[([^]]+)\\]\\] (.*?)(?: \\^([A-Za-z0-9][A-Za-z0-9-]*))?\\s*$")
(define (log-entries text)
  (for*/fold ([all (hash)]) ([l (in-list (string-split text "\n"))] [m (in-value (regexp-match entry l))] #:when (and m (parse-date (second m))))
    (define said (cons (third m) (second m)))
    (define (add all name) (hash-update all (cons (fourth m) name) (lambda (its) (cons said its)) '()))
    (define with-title (add all (fifth m)))
    (if (sixth m) (add with-title (string-append "^" (sixth m))) with-title)))
(define (days-done log note #:title title #:id id #:words words)
  (define its (append (hash-ref log (cons note title) '()) (if id (hash-ref log (cons note (string-append "^" id)) '()) '())))
  (sort (remove-duplicates (for/list ([e (in-list its)] #:when (member (car e) words)) (cdr e))) string<?))

(define (streak days every now)
  (define m (regexp-match #px"^(?:(\\d+) )?(\\p{L}+)" every))
  (define n (or (and m (second m) (string->number (second m))) 1))
  (define unit (if m (regexp-replace #rx"s$" (string-downcase (third m)) "") "day"))
  (define between (* n (cond [(member unit '("day" "weekday")) 1] [(string=? unit "month") 31] [(string=? unit "quarter") 92] [(string=? unit "year") 366] [else 7])))
  (define most (+ between (quotient between 2)))
  (define (away a b)       ; from a to b; Saturdays and Sundays do not count for what is for weekdays
    (if (string=? unit "weekday")
        (for/sum ([i (in-range 1 (add1 (min 30 (date-diff a b))))]) (if (memv (date-weekday (date-add-days a i)) '(0 6)) 0 1))
        (date-diff a b)))
  (let loop ([next now] [left (reverse (filter (lambda (d) (string<=? d now)) days))] [count 0])
    (if (or (null? left) (> (away (first left) next) most)) count (loop (first left) (rest left) (add1 count)))))
