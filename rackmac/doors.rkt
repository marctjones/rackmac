#lang racket/base
;; The stable doors of the core (DEVELOPMENT.md rule 1, decisions §15): the core modules a third-party extension may
;; require. Every other module of rackmac/ outside ext/, and the sibling libraries, are internal: built-ins only.
;; Each extension's own api.rkt is a door too (rule 4); the loader and tools/door-names.rkt add those.
;; One list for the loader (eval.rkt refuses the rest, A6) and the record of door names (tools/door-names.rkt).
(require racket/contract/base)
(provide
 (contract-out
  [stable-core-doors (listof string?)]
  [stable-core-door? (-> string? boolean?)]))

;; Core names: paths inside rackmac/. `#lang rackmac` is its reader and the module language the reader names.
(define stable-core-doors
  '("api.rkt" "services-api.rkt" "text-api.rkt" "buffer-api.rkt" "lang/rackmac.rkt" "lang/reader.rkt"))

(define (stable-core-door? core-name) (and (member core-name stable-core-doors) #t))
