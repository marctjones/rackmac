#lang racket/base
;; Characters by the names that the HTML standard gives them: "alpha" is α. A part has this by `(require rackmac/characters)`, which takes no grant (rackmac #1023).
(require racket/contract/base (only-in "../rackmac-markdown/entities.rkt" entity-lookup))
(provide (contract-out
          [named-character (-> string? (or/c string? #f))]))     ; the name without & and ;, in its own case. A few names mean two characters.

(define (named-character name) (entity-lookup (string-append name ";")))
