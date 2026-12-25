#lang racket/base
;; How a program's lines are moved in and out (rackmac #904). It knows no grammar: a line begins where the one above it does, and one step further in after a line
;; that opens something.
(require racket/contract/base racket/string)
(provide
 (contract-out
  ;; What one step is in these lines: a tab, or as many spaces as the least that a line begins with; without such a line, what is usual in the language.
  [indent-step (-> (listof string?) (or/c #f symbol?) string?)]
  [indent-of (-> string? string?)]                                     ; the spaces and tabs that a line begins with
  ;; What a new line begins with after this much of a line, which is all before the caret.
  [indent-after (-> string? (or/c #f symbol?) string? string?)]
  [to-next-stop (-> string? string? string?)]                          ; what Tab puts in after this much of a line, with this step
  [one-less (-> string? string? exact-nonnegative-integer?)]))         ; how many characters go from the start of a line that moves a step out

(define (indent-of line) (car (regexp-match #rx"^[ \t]*" line)))
(define (indent-step lines language)
  (define least
    (for/fold ([least #f]) ([l (in-list lines)] #:break (equal? least "\t"))
      (define its (indent-of l))
      (cond [(= (string-length its) (string-length l)) least]      ; nothing else is in the line
            [(string-prefix? its "\t") (if least least "\t")]
            [(and (>= (string-length its) 2) (or (not least) (< (string-length its) (string-length least)))) its]
            [else least])))
  (or least (make-string (if (memq language '(python shell)) 4 2) #\space)))

(define (indent-after before language step)
  (define its (indent-of before))
  (define opens
    (case language
      [(python) #rx"[:([{][ \t]*(?:#.*)?$"]
      [(yaml) #rx":[ \t]*$"]
      [(json javascript css) #rx"[([{][ \t]*(?://.*)?$"]
      [(shell) #px"(?:\\{|\\b(?:then|do|else|in))[ \t]*$"]
      [else #f]))
  (if (and opens (regexp-match? opens before)) (string-append its step) its))

(define (to-next-stop before step)
  (define n (string-length step))
  (if (string=? step "\t") step (make-string (- n (remainder (string-length before) n)) #\space)))
(define (one-less line step)
  (define its (indent-of line))
  (cond [(string=? its "") 0]
        [(char=? (string-ref its 0) #\tab) 1]
        [else (min (string-length (car (regexp-match #rx"^ *" its))) (if (string=? step "\t") 4 (string-length step)))]))
