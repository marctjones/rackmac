#lang racket/base
;; Which program reads PDF files (docs/PDF.md): the one place that names it. The library rackmac-pdf talks to whatever is started here, and a test puts a
;; stand-in there.
(require racket/contract/base (only-in "../rally/rally/platform/processes.rkt" launch-sandboxed-worker sandbox-problem worker-kill! worker-stderr worker-stdin worker-stdout worker-subprocess)
         (only-in "../rackmac-pdf/main.rkt" program program?))
(provide
 (contract-out
  ;; What starts one; or, in words for the person, why no PDF file can be read here.
  [pdf-program (-> (or/c string? (-> program?)))]
  [use-pdf-program! (-> (or/c string? (-> program?)) void?)]
  ;; Such a procedure for a program and its arguments. It runs in the system's sandbox and may read those files and folders alone; where there is no sandbox it is not started.
  [sandboxed-pdf-program (->* (path? (listof string?)) (#:read (listof path?)) (or/c string? (-> program?)))]))

(define its "Rackmac cannot show PDF files yet.")
(define (pdf-program) its)
(define (use-pdf-program! p) (set! its p))

(define megabytes 1500)
(define (sandboxed-pdf-program command arguments #:read [read '()])
  (define problem (sandbox-problem))
  (cond
    [problem
     (log-warning "rackmac: PDF files are not read: ~a" problem)
     "Rackmac reads PDF files only where the system can keep the program that does it apart, and here it cannot."]
    [else
     (lambda ()
       (define w (launch-sandboxed-worker command arguments #:read read #:memory-limit megabytes))
       (program (worker-stdin w) (worker-stdout w) (worker-stderr w) (worker-subprocess w) (lambda () (worker-kill! w))))]))
