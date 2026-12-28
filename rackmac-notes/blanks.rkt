#lang racket/base
;; Blanks in a text that is used again, such as a passage or a template (rackmac #1018, #692): {{client}} stands for what is asked for each time. One name is one blank,
;; wherever it stands and in whatever capitals. Blocks of code are left as they are, since braces mean something of their own there.
(require racket/contract/base racket/list racket/string)
(provide
 (contract-out
  [blank-names (-> string? (listof string?))]                       ; as each is written first, in the order they come
  ;; value-of: is given the name in small letters, and gives what takes the place of that blank, or #f to leave it.
  [fill-blanks (-> string? (-> string? (or/c #f string?)) string?)]
  [blank-places (-> string? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]     ; from, to, and the name in small letters
  [blank-key (-> string? string?)]))                                ; the name in small letters

(define blank #px"\\{\\{[ \t]*([^{}\\s](?:[^{}\r\n]{0,78}[^{}\\s])?)[ \t]*\\}\\}")
(define (blank-key name) (string-foldcase (string-normalize-spaces name)))

;; The text in pieces, each with whether it is code: the lines of a block, with those that begin and end it.
(define (pieces text)
  (define-values (done now open)
    (for/fold ([done '()] [now '()] [fence #f]) ([line (in-list (regexp-match* #rx"[^\n]*\n|[^\n]+" text))])
      (define its (cond [(regexp-match #px"^ {0,3}(`{3,}|~{3,})(.*)$" line) => values] [else #f]))
      (cond
        [(and its (not fence)) (values (cons (piece now #f) done) (list line) (second its))]
        [(and its (string-prefix? (second its) fence) (string=? (string-trim (third its)) "")) (values (cons (piece (cons line now) #t) done) '() #f)]
        [else (values done (cons line now) fence)])))
  (reverse (cons (piece now (and open #t)) done)))
(define (piece lines code?) (cons code? (string-append* (reverse lines))))

(define (blank-names text)
  (remove-duplicates
   (for*/list ([piece (in-list (pieces text))] #:unless (car piece) [name (in-list (regexp-match* blank (cdr piece) #:match-select cadr))])
     (string-normalize-spaces name))
   #:key blank-key))

(define (blank-places text)
  (define-values (places _end)
    (for/fold ([places '()] [start 0] #:result (values (reverse places) start)) ([piece (in-list (pieces text))])
      (define found (if (car piece) '() (regexp-match-positions* blank (cdr piece) #:match-select values)))
      (values (for/fold ([places places]) ([m (in-list found)])
                (cons (list (+ start (car (first m))) (+ start (cdr (first m))) (blank-key (substring (cdr piece) (car (second m)) (cdr (second m))))) places))
              (+ start (string-length (cdr piece))))))
  places)

(define (fill-blanks text value-of)
  (define-values (done at)
    (for/fold ([done '()] [at 0]) ([place (in-list (blank-places text))])
      (define value (value-of (third place)))
      (if value (values (list* value (substring text at (first place)) done) (second place)) (values done at))))
  (string-append* (reverse (cons (substring text at) done))))
