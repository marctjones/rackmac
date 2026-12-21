#lang racket/base
;; The database functions the Library index uses (index.rkt), loaded when the index is first enabled or opened, so a
;; launch without one does not pay for db/base and db/sqlite3. Each name is a procedure that calls the real one
;; (database.rkt), keywords included. database.rkt is named by define-runtime-module-path-index, so raco exe still
;; embeds it in Rackmac.app.
;;
;; `load-database!` must run on the window's thread before a background thread uses any of these (enable-library-index!
;; does). Racket does not guard a module's instantiation between threads: when the index's thread loaded db while the
;; window's thread loaded something that shares a module with it, the window's thread linked against a module only half
;; instantiated ("reference to a variable that is uninitialized") and the Markdown commands stayed broken (#921).
;; (racket/lazy-require would do for one thread, but in an extension's namespace it raised "a different instance is
;; already in the destination namespace" for racket/lazy-require itself.) sql-null is a value: `the-sql-null` gives it.
(require racket/runtime-path (for-syntax racket/base))
(provide load-database!
         query-exec query-value query-maybe-value query-rows query-list query-maybe-row
         in-query prepare call-with-transaction disconnect sql-null? exn:fail:sql? sqlite3-connect the-sql-null)

;; Required in this module's own registry, whatever the caller's current-namespace: every thread must reach one
;; instance of db/base.
(define-namespace-anchor here)
(define-runtime-module-path-index database "database.rkt")
(define (database-ref name)   ; name: a symbol, or #f to instantiate only
  (parameterize ([current-namespace (namespace-anchor->empty-namespace here)]) (dynamic-require database name)))

;; Never instantiated: `raco make` does not follow a runtime path, so this makes it compile database.rkt too.
(module compile-deps racket/base (require (only-in "database.rkt")))

;; Instantiates the database modules (some 15 ms the first time, then nothing).
(define (load-database!) (database-ref #f))

(define-syntax-rule (define-lazy name ...)
  (begin
    (define name
      (let ([real #f])
        (procedure-rename
         (make-keyword-procedure
          (lambda (kws kw-args . rest)
            (unless real (set! real (database-ref 'name)))
            (keyword-apply real kws kw-args rest)))
         'name)))
    ...))

(define-lazy query-exec query-value query-maybe-value query-rows query-list query-maybe-row
  in-query prepare call-with-transaction disconnect sql-null? exn:fail:sql? sqlite3-connect)
(define (the-sql-null) (database-ref 'sql-null))
