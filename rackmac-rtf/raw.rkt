#lang racket/base
;; Pieces of RTF as bytes: words of a file as they stand in it, letters, and the state that a paragraph of the file begins in (docs/RTF.md).
(require racket/contract/base racket/list racket/string "lex.rkt" "read.rkt" "words.rkt")
(provide
 (contract-out
  [word (->* (symbol?) ((or/c #f exact-integer?)) bytes?)]     ; \name or \nameN
  [entries->bytes (->* (bytes? entries?) (#:prefix any/c) bytes?)]  ; the last entry first, as everywhere. prefix: the words that say which letters the next are for, where these end
  [letters->bytes (-> string? bytes?)]                         ; with \tab, \line, \page and \column for the letters that as-read stand for them
  [state->bytes (-> bytes? state? bytes?)]
  [ended (-> bytes? bytes?)]                                   ; words, with a space behind them where letters come next
  [blank-bytes? (-> bytes? boolean?)]
  [with-words (-> bytes? (hash/c symbol? (or/c #f exact-integer?)) bytes?)]))   ; a piece with these words' numbers in it changed, or #f for without the word

(define (word name [n #f]) (string->bytes/latin-1 (if n (format "\\~a~a" name n) (format "\\~a" name))))

(define (entry-bytes bs e)
  (define said (subbytes bs (entry-from e) (entry-to e)))
  (define n (bytes-length said))
  (if (and (> n 1) (eqv? (bytes-ref said (sub1 n)) 32)) (subbytes said 0 (sub1 n)) said))

(define (prefix->bytes old new)
  (define-values (was now) (values (or old '(#f #f #f)) (or new '(#f #f #f))))
  (define (part i make) (define v (list-ref now i)) (if (and v (not (equal? v (list-ref was i)))) (make v) #""))
  (bytes-append (part 0 word) (part 1 (lambda (n) (word 'fcs n))) (part 2 word)))
(define (entries->bytes bs entries #:prefix [end 'as-it-is])
  (define out (open-output-bytes))
  (define last-prefix
    (for/fold ([now #f]) ([e (in-list (reverse entries))])
      (write-bytes (prefix->bytes now (entry-prefix e)) out)
      (write-bytes (entry-bytes bs e) out)
      (or (entry-prefix e) now)))
  (unless (eq? end 'as-it-is) (write-bytes (prefix->bytes last-prefix end) out))
  (get-output-bytes out))

(define (state->bytes bs s)
  (ended (bytes-append #"\\pard" (entries->bytes bs (state-paragraph s)) #"\\plain" (entries->bytes bs (state-letters s) #:prefix (state-prefix s)) (word 'uc (state-fallback s)))))

(define (ended b)
  (define n (bytes-length b))
  (if (and (positive? n) (not (memv (bytes-ref b (sub1 n)) '(32 123 125)))) (bytes-append b #" ") b))
(define (blank-bytes? b) (regexp-match? #px#"^[\\s\0}]*$" b))

(define (letters->bytes s)
  (define out (open-output-bytes))
  (define (half n) (write-bytes (word 'u (if (>= n #x8000) (- n #x10000) n)) out) (write-bytes #"?" out))
  (for ([c (in-string s)])
    (define n (char->integer c))
    (case c
      [(#\\ #\{ #\}) (write-bytes #"\\" out) (write-char c out)]
      [(#\tab) (write-bytes #"\\tab " out)] [(#\newline) (write-bytes #"\\line " out)] [(#\page) (write-bytes #"\\page " out)] [(#\vtab) (write-bytes #"\\column " out)]
      [(#\u00A0) (write-bytes #"\\~" out)] [(#\u2011) (write-bytes #"\\_" out)] [(#\u00AD) (write-bytes #"\\-" out)]
      [else (cond [(< n 32) (void)]
                  [(< n 127) (write-char c out)]
                  [(< n #x10000) (half n)]
                  [else (define m (- n #x10000)) (half (+ #xD800 (quotient m #x400))) (half (+ #xDC00 (remainder m #x400)))])]))
  (get-output-bytes out))

(define (with-words bs changes)
  (define l (make-lexer bs))
  (define out (open-output-bytes))
  (let loop ([from 0])
    (case (next! l)
      [(end) (write-bytes bs out from)]
      [(word)
       (define name (lexer-word l))
       (cond [(hash-has-key? changes name)
              (write-bytes bs out from (lexer-from l))
              (define n (hash-ref changes name))
              (when n (write-bytes (word name n) out))
              (write-bytes #" " out)
              (loop (lexer-to l))]
             [else (loop from)])]
      [else (loop from)]))
  (get-output-bytes out))
