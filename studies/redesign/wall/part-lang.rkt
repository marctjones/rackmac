#lang racket/base
;; A study's stand-in for `#lang rackmac/part` (docs/REDESIGN.md section 3.5): a module language that is an allow-list.
;; A name that is not provided here cannot be written in a part. `require` takes only a bare name from allowed-libraries.
;; There is no phase-1 code: macros are `define-syntax-rule` only.
(require (for-syntax racket/base))
(provide (rename-out [#%plain-module-begin #%module-begin] [part-require require])
         provide
         #%app #%datum quote quasiquote unquote unquote-splicing
         define define-values lambda case-lambda let let* letrec let-values let*-values letrec-values
         if cond else => case when unless and or not begin begin0 set!
         define-syntax-rule struct parameterize make-parameter
         with-handlers raise error raise-argument-error raise-arguments-error
         exn? exn-message exn:fail? exn:fail:contract?
         values call-with-values apply void void? procedure? procedure-arity-includes?
         let/ec call-with-escape-continuation dynamic-wind
         for for/list for/fold for/hash for/hasheq for/and for/or for/sum for/first for/last for/vector for*/list for* for*/fold
         in-range in-list in-vector in-string in-hash in-hash-keys in-hash-values in-naturals in-indexed
         eq? eqv? equal? boolean? symbol? string? char? number? integer? exact-integer? exact-nonnegative-integer? real? rational?
         exact? inexact? zero? positive? negative? even? odd? pair? null? list? vector? hash? box? keyword? bytes?
         + - * / = < > <= >= add1 sub1 abs min max quotient remainder modulo expt sqrt exp log floor ceiling round truncate
         exact->inexact inexact->exact number->string string->number
         cons car cdr cadr cddr caddr list list* length append reverse map for-each andmap ormap filter foldl foldr
         member memq memv assoc assq assv list-ref list-tail sort remove remove* build-list null
         string string-length string-ref substring string-append string=? string<? string-ci=? string-upcase string-downcase
         string->list list->string string->symbol symbol->string string->immutable-string string-copy make-string string-set!
         string-join-safe
         char=? char<? char-alphabetic? char-numeric? char-whitespace? char-upcase char-downcase char->integer integer->char
         vector make-vector vector-ref vector-set! vector-length vector->list list->vector build-vector vector->immutable-vector
         hash hasheq make-hash make-hasheq hash-ref hash-set hash-set! hash-remove hash-remove! hash-has-key? hash-count
         hash-keys hash-values hash->list hash-update hash-for-each hash-map
         box unbox set-box!
         bytes bytes-length bytes-ref bytes->string/utf-8 string->bytes/utf-8
         format printf display displayln write newline open-output-string get-output-string open-input-string read-line read-char
         regexp-match regexp-match? regexp-replace regexp-replace* regexp-split
         thread sleep sync make-channel channel-put channel-get make-semaphore semaphore-post semaphore-wait
         current-inexact-milliseconds gensym)

(define (string-join-safe strs sep)
  (apply string-append (if (null? strs) '() (cons (car strs) (for*/list ([s (in-list (cdr strs))] [x (in-list (list sep s))]) x)))))

(begin-for-syntax
  ;; What a part may require. Each is a library with no reach of its own: no files, no eval, no foreign calls.
  (define allowed-libraries '(racket/list racket/string racket/math racket/match racket/set)))

(define-syntax (part-require stx)
  (syntax-case stx ()
    [(_ spec ...)
     (begin
       (for ([s (in-list (syntax->list #'(spec ...)))])
         (unless (and (identifier? s) (memq (syntax-e s) allowed-libraries))
           (raise-syntax-error 'require "a part may require only a library on its list" stx s)))
       #'(require spec ...))]))
