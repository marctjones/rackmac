#lang racket/base
;; What the application is called, and the folder of its own where it keeps what is not a file of the person's.
(require racket/contract/base (only-in "../rally/rally/platform/paths.rkt" app-dirs-data app-paths))
(provide (contract-out [application-name string?] [data-folder (-> path?)]))
(define application-name "Rackmac")
(define (data-folder) (app-dirs-data (app-paths application-name)))
