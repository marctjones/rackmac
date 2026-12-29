#lang racket/base
;; How this run was started, for starting another (launch.rkt). The starter of a packaged application (tools/package/start.rkt) says so before it
;; loads the window; run from its files, Rackmac is started by Racket.
(require racket/contract/base racket/runtime-path (only-in compiler/find-exe find-exe))
(provide (contract-out [run-by! (-> path? void?)]                       ; the application's own program
                       [program-and-arguments (-> (listof path?))]     ; what to run, before Rackmac's own arguments
                       [mcp-argument string?]                          ; what the application's own program is started with to be mcp.rkt
                       [mcp-program-and-arguments (-> (listof string?))]))
(define-runtime-path main "main.rkt")
(define-runtime-path mcp "mcp.rkt")
(define mcp-argument "--mcp")
(define own #f)
(define (run-by! program) (set! own program))
(define (program-and-arguments) (if own (list own) (list (find-exe) main)))
(define (mcp-program-and-arguments) (if own (list (path->string own) mcp-argument) (map path->string (list (find-exe) (simplify-path mcp)))))
