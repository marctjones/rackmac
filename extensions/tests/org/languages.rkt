#lang racket/base
;; The extension's own languages.rkt, whose language only the loader of parts has, read here as a plain module.
(require racket/include (for-syntax racket/base))
(include/reader "../../org/languages.rkt"
                (lambda (source in)
                  (when (= 1 (let-values ([(_line _column position) (port-next-location in)]) position)) (read-line in))
                  (read-syntax source in)))
