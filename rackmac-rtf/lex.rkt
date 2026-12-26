#lang racket/base
;; The tokens of an RTF file, each with the bytes that it stands in, so that what is not changed can be written as it was (docs/RTF.md).
;; Nothing here says what a word means. A file that is damaged gives the tokens that it has, and never an error.
(require racket/contract/base)
(provide
 (contract-out
  [make-lexer (->* (bytes?) (exact-nonnegative-integer? exact-nonnegative-integer?) lexer?)]    ; from, to
  ;; What the next token is: 'open 'close 'word 'symbol 'hex 'text 'binary or 'end. The rest of it is in the lexer until the next one is asked for.
  [next! (-> lexer? symbol?)]
  [back-to! (-> lexer? exact-nonnegative-integer? void?)]      ; read on from this place
  ;; the token's bytes: from, to
  [lexer-from (-> lexer? exact-nonnegative-integer?)]
  [lexer-to (-> lexer? exact-nonnegative-integer?)]
  [lexer-word (-> lexer? (or/c #f symbol?))]                   ; of a 'word, its name
  [lexer-number (-> lexer? (or/c #f exact-integer?))]          ; of a 'word, its number or #f; of a 'symbol and of a 'hex, the byte
  [lexer-data (-> lexer? exact-nonnegative-integer?)]))        ; of a 'binary, where its bytes begin

(struct lexer (bytes end [from #:mutable] [to #:mutable] [word #:mutable] [number #:mutable] [data #:mutable]))
(define (make-lexer bytes [from 0] [to (bytes-length bytes)]) (lexer bytes (min to (bytes-length bytes)) from from #f #f 0))
(define (back-to! l at) (set-lexer-to! l at))

(define longest-word 32)
(define most-digits 10)
(define (letter? b) (or (<= 97 b 122) (<= 65 b 90)))
(define (digit? b) (<= 48 b 57))
(define (hex-digit b) (cond [(digit? b) (- b 48)] [(<= 97 b 102) (- b 87)] [(<= 65 b 70) (- b 55)] [else #f]))

(define (next! l)
  (define bs (lexer-bytes l))
  (define end (lexer-end l))
  (define (at i) (if (< i end) (bytes-ref bs i) 0))
  ;; the ends of lines between tokens say nothing, nor do the zeros that some programs leave behind the text
  (define from (let skip ([i (lexer-to l)]) (if (and (< i end) (memv (bytes-ref bs i) '(10 13 0))) (skip (add1 i)) i)))
  (define (token kind to #:word [word #f] #:number [number #f] #:data [data 0])
    (set-lexer-from! l from) (set-lexer-to! l (min to end)) (set-lexer-word! l word) (set-lexer-number! l number) (set-lexer-data! l data)
    kind)
  (cond
    [(>= from end) (token 'end end)]
    [else
     (case (integer->char (bytes-ref bs from))
       [(#\{) (token 'open (add1 from))]
       [(#\}) (token 'close (add1 from))]
       [(#\\)
        (define next (at (add1 from)))
        (cond
          [(letter? next)
           (define name-end (let loop ([i (add1 from)]) (if (and (< i end) (< (- i from) longest-word) (letter? (bytes-ref bs i))) (loop (add1 i)) i)))
           (define minus? (and (eqv? (at name-end) 45) (digit? (at (add1 name-end)))))
           (define digits-from (if minus? (add1 name-end) name-end))
           (define digits-end (let loop ([i digits-from]) (if (and (< i end) (< (- i digits-from) most-digits) (digit? (bytes-ref bs i))) (loop (add1 i)) i)))
           (define number (and (< digits-from digits-end) (let ([n (for/fold ([n 0]) ([b (in-bytes bs digits-from digits-end)]) (+ (* 10 n) (- b 48)))]) (if minus? (- n) n))))
           (define word-end (if (eqv? (at digits-end) 32) (add1 digits-end) digits-end))
           (define name (string->symbol (bytes->string/latin-1 bs #f (add1 from) name-end)))
           (if (eq? name 'bin)
               (token 'binary (+ word-end (max 0 (or number 0))) #:word name #:number number #:data (min end word-end))
               (token 'word word-end #:word name #:number number))]
          [(and (eqv? next 39) (hex-digit (at (+ from 2))) (hex-digit (at (+ from 3))))
           (token 'hex (+ from 4) #:number (+ (* 16 (hex-digit (at (+ from 2)))) (hex-digit (at (+ from 3)))))]
          [else (token 'symbol (+ from 2) #:number next)])]
       [else (token 'text (let loop ([i from]) (if (and (< i end) (not (memv (bytes-ref bs i) '(92 123 125 10 13 0)))) (loop (add1 i)) i)))])]))
