#lang racket/base
;; The database functions the Library index uses (index.rkt), loaded on first use. db/base and db/sqlite3 cost some
;; 170 ms and their garbage at launch (tools/bench.rkt, 2026-12-21); the index first connects on its worker thread
;; after the window is up (enable-library-index!), so they now load there, off the launch's path.
;; Each name is a procedure that requires its module the first time it is called and then calls the real one, keywords
;; included. The modules are named by define-runtime-module-path-index, so raco exe still embeds them in Rackmac.app.
;; (racket/lazy-require does the same, but in an extension's namespace it raised "a different instance is already in
;; the destination namespace" for racket/lazy-require itself.) sql-null is a value: `the-sql-null` gives it.
(require racket/runtime-path (for-syntax racket/base))
(provide query-exec query-value query-maybe-value query-rows query-list query-maybe-row
         in-query prepare call-with-transaction disconnect sql-null? exn:fail:sql? sqlite3-connect the-sql-null)

;; Required in this module's own registry, whichever thread asks first and whatever its current-namespace: the worker
;; connects and the window's thread queries, and both must reach one instance of db/base.
(define-namespace-anchor here)
(define (require-here mpi name)
  (parameterize ([current-namespace (namespace-anchor->empty-namespace here)]) (dynamic-require mpi name)))

(define-runtime-module-path-index db-base 'db/base)
(define-runtime-module-path-index db-sqlite3 'db/sqlite3)

(define-syntax-rule (define-lazy mpi name ...)
  (begin
    (define name
      (let ([real #f])
        (procedure-rename
         (make-keyword-procedure
          (lambda (kws kw-args . rest)
            (unless real (set! real (require-here mpi 'name)))
            (keyword-apply real kws kw-args rest)))
         'name)))
    ...))

(define-lazy db-base query-exec query-value query-maybe-value query-rows query-list query-maybe-row
  in-query prepare call-with-transaction disconnect sql-null? exn:fail:sql?)
(define-lazy db-sqlite3 sqlite3-connect)
(define (the-sql-null) (require-here db-base 'sql-null))
