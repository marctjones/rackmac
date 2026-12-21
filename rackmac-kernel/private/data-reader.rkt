#lang racket/base
;; The kernel's one reader of data files (docs/DATA-IDIOMS.md §10, DECISIONS.md entry 10): manifests, settings, anything
;; written by someone else. It evaluates nothing, and what it returns can only be lists, symbols, strings, numbers,
;; booleans and keywords. No reader parameter turns off #s(...), hash or vector literals, so the datum is walked.
(provide read-data data?)

(define max-bytes (* 64 1024))

(define (data? v)
  (or (symbol? v) (string? v) (number? v) (boolean? v) (keyword? v)
      (and (list? v) (andmap data? v))))

;; Reads the one datum of `in`, refusing more than one, more than `limit` bytes, and anything that is not plain data.
(define (read-data in #:limit [limit max-bytes])
  (define bytes (read-bytes (add1 limit) in))
  (define content (if (eof-object? bytes) #"" bytes))
  (when (> (bytes-length content) limit) (raise-arguments-error 'read-data "the file is too large" "limit in bytes" limit))
  (define port (open-input-bytes content))
  (port-count-lines! port)
  (define (next)
    (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f] [read-accept-box #f]
                   [read-accept-graph #f] [read-accept-quasiquote #f] [read-accept-dot #f] [read-accept-infix-dot #f]
                   [read-case-sensitive #t] [current-readtable #f] [read-on-demand-source #f])
      (read port)))
  (define datum (next))
  (when (eof-object? datum) (error 'read-data "the file is empty"))
  (unless (eof-object? (next)) (error 'read-data "the file holds more than one datum"))
  (unless (data? datum)
    (error 'read-data "the file holds something other than lists, symbols, strings, numbers, booleans and keywords"))
  (string-copy-immutable datum))
;; Strings a reader makes are mutable or interned as it likes; the values handed on are immutable.
(define (string-copy-immutable v)
  (cond [(string? v) (string->immutable-string v)] [(list? v) (map string-copy-immutable v)] [else v]))
