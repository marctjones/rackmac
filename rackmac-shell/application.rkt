#lang racket/base
;; What the application is called, and the folder of its own where it keeps what is not a file of the person's.
(require racket/contract/base (only-in "../rally/rally/platform/paths.rkt" app-dirs-data app-paths))
(provide (contract-out [application-name string?] [data-folder (-> path?)]
                       [doors-folder (-> path?)]))
(define application-name "Rackmac")
(define (data-folder) (app-dirs-data (app-paths application-name)))
;; Where the file is by which mcp.rkt finds the connection of a running Rackmac (claude-code.rkt). In Rackmac's own folder, which no part can be given.
(define (doors-folder) (build-path (data-folder) "doors"))
