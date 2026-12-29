#lang racket/base
;; How this run was started, for starting another (launch.rkt). The starter of a packaged application (tools/package/start.rkt) says so before it
;; loads the window; run from its files, Rackmac is started by Racket.
(require racket/contract/base racket/runtime-path (only-in compiler/find-exe find-exe))
(provide (contract-out [run-by! (-> path? (listof string?) void?)]      ; the application's own program, and the arguments that make it a Racket for the files after them
                       [packaged-racket (-> (or/c #f (cons/c path? (listof string?))))]      ; those two, or #f when Rackmac was not started so
                       [program-and-arguments (-> (listof path?))]))    ; what to run, before Rackmac's own arguments
(define-runtime-path main "main.rkt")
(define own #f)
(define (run-by! program racket-arguments) (set! own (cons program racket-arguments)))
(define (packaged-racket) own)
(define (program-and-arguments) (if own (list (car own)) (list (find-exe) main)))
