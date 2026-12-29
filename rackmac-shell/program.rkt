#lang racket/base
;; How this run was started, for starting another (launch.rkt). The starter of a packaged application (tools/package/start.rkt) says so before it
;; loads the window; run from its files, Rackmac is started by Racket.
(require racket/contract/base racket/runtime-path (only-in compiler/find-exe find-exe))
(provide (contract-out [run-by! (->* (path? (listof string?)) (path?) void?)]      ; the application's own program, and the arguments that make it a Racket for the files after them; the folder of the whole application
                       [application-folder (-> (or/c #f path?))]     ; that folder, or #f when Rackmac was not started so
                       [packaged-racket (-> (or/c #f (cons/c path? (listof string?))))]      ; those two, or #f when Rackmac was not started so
                       [program-and-arguments (-> (listof path?))]     ; what to run, before Rackmac's own arguments
                       [mcp-argument string?]                          ; what the application's own program is started with to be mcp.rkt
                       [mcp-program-and-arguments (-> (listof string?))]))
(define-runtime-path main "main.rkt")
(define-runtime-path mcp "mcp.rkt")
(define mcp-argument "--mcp")
(define own #f)
(define whole #f)
(define (run-by! program racket-arguments [folder #f])     ; no keyword: the starter has an instance of racket/base of its own, whose keywords are not ours
  (set! own (cons program racket-arguments))
  (set! whole folder))
(define (application-folder) whole)
(define (packaged-racket) own)
(define (program-and-arguments) (if own (list (car own)) (list (find-exe) main)))
(define (mcp-program-and-arguments) (if own (list (path->string (car own)) mcp-argument) (map path->string (list (find-exe) (simplify-path mcp)))))
