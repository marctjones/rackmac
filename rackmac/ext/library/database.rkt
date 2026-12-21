#lang racket/base
;; The database functions the Library index uses, as plain variables. db/base exports most of them through contract-out,
;; which makes each a macro: `dynamic-require` of a macro expands it, and that instantiates syntax/parse and its contract
;; support at run time (some 20 to 30 ms, 2026-12-21). `dynamic-require` of a variable only instantiates the module.
;; db-lazy.rkt loads this one; nothing else requires it.
(require (prefix-in db: db/base) (prefix-in db: db/sqlite3))
(provide (rename-out [-query-exec query-exec] [-query-value query-value] [-query-maybe-value query-maybe-value]
                     [-query-rows query-rows] [-query-list query-list] [-query-maybe-row query-maybe-row]
                     [-in-query in-query] [-prepare prepare] [-call-with-transaction call-with-transaction]
                     [-disconnect disconnect] [-sql-null? sql-null?] [-exn:fail:sql? exn:fail:sql?]
                     [-sqlite3-connect sqlite3-connect] [-sql-null sql-null]))

(define -query-exec db:query-exec)
(define -query-value db:query-value)
(define -query-maybe-value db:query-maybe-value)
(define -query-rows db:query-rows)
(define -query-list db:query-list)
(define -query-maybe-row db:query-maybe-row)
(define -in-query db:in-query)
(define -prepare db:prepare)
(define -call-with-transaction db:call-with-transaction)
(define -disconnect db:disconnect)
(define -sql-null? db:sql-null?)
(define -exn:fail:sql? db:exn:fail:sql?)
(define -sqlite3-connect db:sqlite3-connect)
(define -sql-null db:sql-null)
