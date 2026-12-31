#lang racket/base
;; What Rackmac and the program apart say to each other, as JSON (docs/PARTS-APART.md), since that is what a request of Rally's rally/extensions carries. It is plain data: lists, texts,
;; numbers, true and false. The rest is an object with one key that says what it is, and nothing that is read makes a structure or runs anything.
(require racket/list racket/match)
(provide value->json json->value)

(define (value->json v)
  (cond
    [(or (boolean? v) (string? v) (and (exact-integer? v) (< (abs v) (expt 2 53)))) v]
    [(symbol? v) (hasheq 'name (symbol->string v))]
    [(keyword? v) (hasheq 'keyword (keyword->string v))]
    [(number? v) (hasheq 'number (number->string v))]
    [(char? v) (hasheq 'char (string v))]
    [(bytes? v) (hasheq 'bytes (bytes->string/latin-1 v))]
    [(void? v) (hasheq 'nothing #t)]
    [(list? v) (map value->json v)]
    [(vector? v) (hasheq 'vector (map value->json (vector->list v)))]
    [(hash? v) (hasheq (if (hash-eq? v) 'table 'table-by-content)
                       (for/list ([(k x) (in-hash v)]) (list (value->json k) (value->json x))))]
    [else (raise-arguments-error 'value->json "only plain data goes from one program to the other" "value" v)]))

(define longest-number 400)
(define (json->value j)
  (define (wrong) (raise-arguments-error 'json->value "this is not what the other program may say" "value" j))
  (match j
    [(? boolean?) j]
    [(? string?) (string->immutable-string j)]
    [(? exact-integer?) j]
    [(? list?) (map json->value j)]
    [(hash-table ('name (? string? s))) (string->symbol s)]
    [(hash-table ('keyword (? string? s))) (string->keyword s)]
    ;; digits alone, since "1e999999999" would make a number of any size
    [(hash-table ('number (? string? s)))
     (define n (and (< (string-length s) longest-number) (regexp-match? #px"^[+-]?([0-9]+(/[0-9]+)?|[0-9]*[.][0-9]*(e[+-]?[0-9]{1,3})?|inf[.]0|nan[.]0|[0-9]+e[+-]?[0-9]{1,3})$" s) (string->number s)))
     (if (real? n) n (wrong))]
    [(hash-table ('char (? string? s))) (if (= 1 (string-length s)) (string-ref s 0) (wrong))]
    [(hash-table ('bytes (? string? s))) (if (for/and ([c (in-string s)]) (char<? c #\u100)) (bytes->immutable-bytes (string->bytes/latin-1 s)) (wrong))]
    [(hash-table ('nothing #t)) (void)]
    [(hash-table ('vector (? list? l))) (vector->immutable-vector (list->vector (map json->value l)))]
    [(hash-table ('table (? pairs? l))) (table l (hasheq))]
    [(hash-table ('table-by-content (? pairs? l))) (table l (hash))]
    [_ (wrong)]))
(define (pairs? v) (and (list? v) (andmap (lambda (p) (and (list? p) (= 2 (length p)))) v)))
(define (table l empty) (for/fold ([h empty]) ([p (in-list l)]) (hash-set h (json->value (first p)) (json->value (second p)))))
