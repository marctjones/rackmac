#lang racket/base
;; A formula as it stands in a cell. A file writes one that fills a column of cells once, for the first of them, and the others say only that they
;; have the same one: that is a moved, whose text is made when somebody looks at it.
(require racket/contract/base racket/string)
(provide
 (struct-out moved)       ; without a contract, for the reason in sheet.rkt
 (contract-out
  [formula->string (-> (or/c string? moved?) string?)]
  [letters->column (-> string? exact-nonnegative-integer?)]
  [column->letters (-> exact-nonnegative-integer? string?)]))

(struct moved (text rows columns) #:authentic)     ; a string, and two whole numbers: how far it is from the cell that has the text

(define (letters->column s) (sub1 (for/fold ([n 0]) ([c (in-string s)]) (+ (* 26 n) (- (char->integer (char-upcase c)) 64)))))
(define (column->letters i)
  (let next ([n i] [out '()])
    (define all (cons (integer->char (+ 65 (remainder n 26))) out))
    (if (< n 26) (list->string all) (next (sub1 (quotient n 26)) all))))

;; What is in quotes is a text, or the name of a sheet. A name before ( is a function's, as in LOG10(.
(define quoted #px"\"[^\"]*\"|'[^']*'")
(define place #px"(?<![A-Za-z0-9_.$])(\\$?)([A-Z]{1,3})(\\$?)([1-9][0-9]{0,6})(?![A-Za-z0-9_.(])")
(define columns-only #px"(?<![A-Za-z0-9_.$])(\\$?)([A-Z]{1,3}):(\\$?)([A-Z]{1,3})(?![A-Za-z0-9_.(])")

(define (formula->string f)
  (cond
    [(string? f) f]
    [else
     (define (column fixed letters)
       (define c (letters->column letters))
       (string-append fixed (if (string=? fixed "") (column->letters (max 0 (+ c (moved-columns f)))) letters)))
     (define (row fixed digits) (string-append fixed (if (string=? fixed "") (number->string (max 1 (+ (string->number digits) (moved-rows f)))) digits)))
     (define (shift s)
       (define places (regexp-replace* place s (lambda (_all a letters b digits) (string-append (column a letters) (row b digits)))))
       (regexp-replace* columns-only places (lambda (_all a from b to) (string-append (column a from) ":" (column b to)))))
     (define text (moved-text f))
     (define-values (out at)
       (for/fold ([out '()] [at 0]) ([p (in-list (regexp-match-positions* quoted text))])
         (values (list* (substring text (car p) (cdr p)) (shift (substring text at (car p))) out) (cdr p))))
     (string-append* (reverse (cons (shift (substring text at)) out)))]))
