#lang racket/base
;; What Search All Notes is asked: words, and tag:, folder: and due: that narrow them (rackmac #898).
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-markdown/outline.rkt" date-add-days)
         "date-words.rkt")
(provide (contract-out
          [struct query ([words (listof string?)] [tags (listof string?)] [folders (listof string?)]
                         [due (or/c #f (cons/c (or/c #f string?) (or/c #f string?)))])]
          [read-query (-> string? query?)]
          [query-problem (-> string? (or/c #f string?))]
          [query-empty? (-> query? boolean?)]))

(struct query (words tags folders due) #:transparent)

(define (tokens q) (regexp-match* #px"\\S*\"[^\"]*\"|\\S+" (string-normalize-nfc q)))
(define (iso? s) (regexp-match? #px"^\\d{4}-\\d{2}-\\d{2}$" s))
(define (due-range s)
  (define now (today))
  (case s
    [("today") (cons now now)]
    [("tomorrow") (let ([d (date-add-days now 1)]) (cons d d))]
    [("week") (cons now (date-add-days now 6))]
    [("month") (cons now (date-add-days now 30))]
    [("overdue") (cons #f (date-add-days now -1))]
    [else
     (cond [(iso? s) (cons s s)]
           [(regexp-match #px"^(\\d{4}-\\d{2}-\\d{2})\\.\\.(\\d{4}-\\d{2}-\\d{2})$" s) => (lambda (m) (cons (cadr m) (caddr m)))]
           [else #f])]))

(define (read-query q)
  (define words '()) (define tags '()) (define folders '()) (define due #f) (define bad? #f)
  (for ([tok (in-list (tokens q))])
    (cond
      [(and (> (string-length tok) 1) (char=? (string-ref tok 0) #\#)) (set! tags (cons (substring tok 1) tags))]
      [(regexp-match #rx"^(?i:tag):#?(.+)$" tok) => (lambda (m) (set! tags (cons (cadr m) tags)))]
      [(regexp-match #rx"^(?i:folder):(.+)$" tok) => (lambda (m) (set! folders (cons (string-trim (cadr m) "\"") folders)))]
      [(regexp-match #rx"^(?i:due):(.*)$" tok)
       => (lambda (m) (define r (due-range (cadr m))) (if r (set! due r) (set! bad? #t)))]
      [else (define w (string-trim tok "\"")) (unless (string=? w "") (set! words (cons w words)))]))
  (query (remove-duplicates (reverse words)) (reverse tags) (reverse folders) (and (not bad?) due)))

(define (query-problem q)
  (and (for/or ([tok (in-list (tokens q))])
         (define m (regexp-match #rx"^(?i:due):(.*)$" tok))
         (and m (not (due-range (cadr m)))))
       "After due: comes today, tomorrow, week, month, overdue, a date like 2026-11-01, or two dates with .. between."))

(define (query-empty? q)
  (and (null? (query-words q)) (null? (query-tags q)) (null? (query-folders q)) (not (query-due q))))
