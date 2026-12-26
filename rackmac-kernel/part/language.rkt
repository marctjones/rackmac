#lang racket/base
;; The language of a part, `#lang rackmac/part` (docs/REDESIGN.md §3.3, §3.5): an allow-list. What is not provided here
;; cannot be written in a part, and `require` takes only a library named here or a module of the same part. There is no
;; phase-1 code: a part's macros are define-syntax-rule's.
;;
;; Before a name is added: it must reach no file, connection, program, namespace, custodian or inspector, and no value
;; made with it may run the part's code in whoever holds the value (no struct property, no generic interface).
(require (for-syntax racket/base)
         (only-in "../private/compartment.rkt" start-work)
         "../private/part-doors.rkt"
         "../private/doors.rkt"
         ;; Required so that they are there to be attached to a part's namespace with this module.
         (only-in racket/list) (only-in racket/math) (only-in racket/string) (only-in "match.rkt") (only-in "set.rkt")
         (only-in "text.rkt") (only-in "undo.rkt") (only-in "documents.rkt") (only-in "data.rkt"))
(provide (rename-out [#%plain-module-begin #%module-begin] [part-require require])
         ;; What the kernel gives: names, services, commands, grants (REDESIGN.md §3.4).
         (all-from-out "../private/part-doors.rkt")
         ;; What is outside Rackmac, each with its grant.
         (all-from-out "../private/doors.rkt")
         provide struct-out all-defined-out rename-out except-out prefix-in only-in rename-in except-in
         #%app #%datum quote quasiquote unquote unquote-splicing
         define define-values lambda λ case-lambda let let* letrec let-values let*-values letrec-values
         if cond else => case when unless and or not begin begin0 set! do
         define-syntax-rule struct parameterize make-parameter
         with-handlers raise error raise-argument-error raise-arguments-error
         exn? exn-message exn:fail? exn:fail:contract?
         values call-with-values apply void void? procedure? procedure-arity-includes? keyword-apply
         let/ec call-with-escape-continuation dynamic-wind
         ;; loops
         for for/list for/fold for/foldr for/hash for/hasheq for/and for/or for/sum for/product for/first for/last for/vector for/lists
         for* for*/list for*/fold for*/hash for*/hasheq for*/and for*/or for*/sum for*/first for*/vector
         in-range in-inclusive-range in-list in-vector in-string in-bytes in-hash in-hash-keys in-hash-values in-hash-pairs
         in-naturals in-indexed in-value in-parallel
         ;; what a value is
         eq? eqv? equal? boolean? symbol? string? char? number? integer? exact-integer? exact-nonnegative-integer?
         exact-positive-integer? real? rational? exact? inexact? zero? positive? negative? even? odd?
         pair? null? list? vector? hash? box? keyword? bytes? regexp? eof-object? immutable?
         ;; numbers
         + - * / = < > <= >= add1 sub1 abs min max quotient remainder modulo quotient/remainder gcd lcm
         expt sqrt integer-sqrt exp log sin cos tan atan floor ceiling round truncate numerator denominator
         exact->inexact inexact->exact number->string string->number bitwise-and bitwise-ior bitwise-xor bitwise-not
         arithmetic-shift random
         ;; lists
         cons car cdr caar cadr cdar cddr caddr cadddr null list list* length append reverse map for-each andmap ormap filter foldl foldr
         member memq memv memf findf assoc assq assv assf list-ref list-tail sort remove remq remove* build-list make-list
         ;; text
         string string-length string-ref substring string-append string-append-immutable string=? string<? string>? string-ci=? string-ci<?
         string-upcase string-downcase string-titlecase string-foldcase string-normalize-nfc string-normalize-nfd string->list list->string string->symbol symbol->string
         symbol<? string->keyword keyword->string string->immutable-string string-copy make-string
         string-set! string-fill! build-string
         char=? char<? char-alphabetic? char-numeric? char-whitespace? char-punctuation? char-upper-case? char-lower-case?
         char-upcase char-downcase char->integer integer->char
         format printf display displayln write writeln newline
         open-output-string get-output-string open-input-string read-line read-char peek-char read-string eof
         ;; for the ports of a connection, which only network-connect gives
         read-bytes read-bytes-line write-string write-bytes flush-output close-input-port close-output-port
         regexp pregexp regexp-quote regexp-match regexp-match* regexp-match? regexp-match-positions regexp-match-positions*
         regexp-replace regexp-replace* regexp-split
         ;; vectors, hashes, boxes, bytes
         vector vector-immutable make-vector vector-ref vector-set! vector-length vector->list list->vector build-vector
         vector->immutable-vector vector-copy! vector-fill!
         hash hasheq hasheqv make-hash make-hasheq make-hasheqv make-immutable-hash make-immutable-hasheq
         hash-ref hash-ref! hash-set hash-set! hash-set* hash-remove hash-remove! hash-has-key? hash-count hash-empty?
         hash-keys hash-values hash->list hash-update hash-update! hash-clear! hash-for-each hash-map hash-copy
         box box-immutable unbox set-box!
         bytes make-bytes bytes-length bytes-ref bytes-set! subbytes bytes-append bytes->list list->bytes bytes=?
         bytes->string/utf-8 string->bytes/utf-8 bytes->immutable-bytes
         ;; time: `start-work` stands for `thread`, which a part does not have (REDESIGN.md §16, point 4)
         start-work sleep sync sync/timeout make-channel channel-put channel-get
         make-semaphore semaphore-post semaphore-wait semaphore-try-wait?
         current-inexact-milliseconds current-inexact-monotonic-milliseconds gensym)

(begin-for-syntax
  ;; The libraries a part may require: the name it writes, and where it is found.
  (define libraries '(racket/list racket/math racket/string))
  (define sifted (hasheq 'racket/match "match.rkt" 'racket/set "set.rkt"
                         'rackmac/text "text.rkt" 'rackmac/undo "undo.rkt" 'rackmac/documents "documents.rkt" 'rackmac/data "data.rkt"))
  ;; What the program with the window offers (private/libraries.rkt). The loader has declared one under its name when the part may have it.
  (define offered '(rackmac/elements rackmac/editor rackmac/views rackmac/shell rackmac/code rackmac/docx rackmac/docling rackmac/mail rackmac/old-office rackmac/pages rackmac/to-read rackmac/days rackmac/pdf rackmac/sheets rackmac/pictures rackmac/slides rackmac/spelling rackmac/markdown))
  (define (declared? name) (module-declared? (list 'quote name) #f))
  ;; Asked when a part is compiled, for while this module itself is compiled it has no path yet.
  (define (beside file)
    (define-values (folder _name _dir?)
      (split-path (resolved-module-path-name (module-path-index-resolve (syntax-source-module #'here)))))
    (list #'file (path->string (build-path folder file))))
  ;; What to require for what the part wrote, or #f. `file` and `quote` are this module's, since a part has no `file`. The loader declares each module of a part under its file's name.
  (define (found spec)
    (define name (syntax-e spec))
    (cond [(memq name libraries) name]
          [(and (symbol? name) (hash-ref sifted name #f)) => beside]
          [(and (memq name offered) (declared? name)) (list #'quote name)]
          ;; Only what can be the name of a part's file: a quoted name can also be a primitive module of Racket's, such as
          ;; #%kernel, and a macro can make a require that the loader has not seen.
          [(and (string? name) (regexp-match? #px"^[A-Za-z0-9][A-Za-z0-9_-]*[.]rkt$" name)) (list #'quote (string->symbol name))]
          [else #f])))
  ;; A library or a file of this part, perhaps with a prefix or with only some names: two libraries may give the same name.
  (define (resolved spec)
    (define d (syntax->datum spec))
    (define (of path)
      (define got (found (datum->syntax spec path)))
      (and got (if (syntax? got) (syntax->datum got) got)))
    (cond [(or (symbol? d) (string? d)) (found spec)]
          [(and (pair? d) (eq? (car d) 'prefix-in) (= (length d) 3) (symbol? (cadr d)))
           (let ([inner (of (caddr d))]) (and inner (list 'prefix-in (cadr d) inner)))]
          [(and (pair? d) (memq (car d) '(only-in except-in)))
           (let ([inner (of (cadr d))]) (and inner (cons (car d) (cons inner (cddr d)))))]
          [(and (pair? d) (eq? (car d) 'rename-in))
           (let ([inner (of (cadr d))]) (and inner (cons 'rename-in (cons inner (cddr d)))))]
          [else #f])))

(define-syntax (part-require stx)
  (syntax-case stx ()
    [(_ spec ...)
     (with-syntax ([(module-path ...)
                    (for/list ([s (in-list (syntax->list #'(spec ...)))])
                      (datum->syntax s
                                     (or (resolved s)
                                         (raise-syntax-error 'require
                                                             (let ([name (syntax-e s)])
                                                               (if (memq name offered)
                                                                   "a part has this library only in a program with a window, and when it was given what the library needs"
                                                                   "a part may require only a library on its list, or a file of its own"))
                                                             stx s))
                                     s))])
       #'(require module-path ...))]))
